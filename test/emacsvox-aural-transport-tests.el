;;; emacsvox-aural-transport-tests.el --- Concrete transport tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Test source-boundary capture, concrete cue and voice compilation, strict
;; queue ordering, legacy adapters, and owned Pulse/PipeWire sample lifecycles.

;;; Code:

(require 'cl-lib)
(require 'benchmark)
(require 'ert)
(require 'ert-x)
(require 'seq)
(require 'emacsvox-sounds)
(require 'emacsvox-aural-description)
(require 'emacsvox-aural-submission)
(require 'emacsvox-aural-provider-workflows)
(require 'tts-speak)
(require 'voice-setup)

(defvar emacsvox-pronounce-personality)
(defvar emacsvox-pronounce-table)
(defvar omnivox-average-pitch-contrast)
(declare-function omnivox--portable-style-acss "omnivox-voices" (style))

(defmacro emacsvox-test--with-transport-scheme (&rest body)
  "Run BODY with isolated scheme and contextual override state."
  (declare (indent 0) (debug t))
  `(let* ((emacsvox-aural-scheme-registry
          (make-hash-table :test #'eq))
         (emacsvox-aural-module-fragment-registry
          (make-hash-table :test #'eq))
         (emacsvox-aural-feature-fragment-registry
          (make-hash-table :test #'eq))
         (emacsvox-aural-feature-fragment-example-registry
          (make-hash-table :test #'equal))
         (emacsvox-aural-enabled-feature-fragments nil)
         (emacsvox-aural-user-rules nil)
         (emacsvox-aural-session-rules nil)
         (emacsvox-aural-buffer-rules nil)
         (emacsvox-aural-configuration-generation 0)
         (emacsvox-aural-configuration-changed-hook nil)
         (emacsvox-aural--current-rules-cache
          (make-hash-table :test #'equal))
         (emacsvox-aural--provider-cache
          (make-hash-table :test #'equal))
         (emacsvox-aural--current-rules-cache-hits 0)
         (emacsvox-aural--current-rules-cache-misses 0)
         (emacsvox-aural-presentation-history nil)
         (emacsvox-aural-presentation-history-limit 20)
         (emacsvox-aural--presentation-sequence 0)
         (emacsvox-aural-history-record-interface-presentations nil)
         (emacsvox-aural--file-digest-cache
          (make-hash-table :test #'equal))
         (emacsvox-aural-unsupported-volume-policy 'degrade)
         (emacsvox-aural-active-scheme 'default)
         (emacsvox-aural-feature-fragment-order nil)
         (emacsvox-aural-resource-pack-registry
          (make-hash-table :test #'eq))
         (emacsvox-aural-resource-overlay-registry
          (make-hash-table :test #'eq))
         (emacsvox-aural--resource-pack-discovery-registry
          emacsvox-aural-resource-pack-registry)
         (emacsvox-aural-resource-generation 0)
         (emacsvox-aural--effective-assets-cache
          (make-hash-table :test #'equal))
         (emacsvox-aural--resource-spatialization-cache
          (make-hash-table :test #'equal))
         (emacsvox-aural-resource-packs-changed-hook nil)
         (emacsvox-aural-resource-overlays-changed-hook nil)
         (emacsvox-aural--defer-resource-pack-notifications nil)
         (emacsvox-aural--resource-pack-notification-pending nil)
         (emacsvox-aural-disabled-resource-overlays nil)
         (emacsvox-aural-face-presentation-enabled t)
         (emacsvox-aural-face-presentation-changed-hook nil)
         (emacsvox-sounds-current-pack 'chimes)
         (emacsvox-aural-spatial-enabled t)
         (emacsvox-aural-spatial-speech-enabled t)
         (emacsvox-aural-spatial-cue-enabled t)
         (emacsvox-aural-spatial-output 'auto)
         (emacsvox-aural-spatial-maximum-separation 1.0)
         (emacsvox-aural-spatial-remapping 'normal)
         (emacsvox-aural-speech-balance-function nil)
         (emacsvox-aural-queued-cue-balance-function nil))
     (emacsvox-aural--register-default-scheme)
     (emacsvox-aural-register-bundled-resources emacsvox-sounds-dir)
     ,@body))

(defun emacsvox-test--transport-scheme (rules)
  "Register and select a transport test scheme containing RULES."
  (emacsvox-aural-register-scheme
   (list
    :schema-version 1
    :id 'transport-test
    :summary "Concrete transport test scheme"
    :parent 'default
    :rules rules))
  (set 'emacsvox-aural-active-scheme 'transport-test))

(defun emacsvox-test--capture-native-timeline (text &rest arguments)
  "Capture final wire and submission for native TEXT and ARGUMENTS.
Use a private process advertising structured delivery, without sending audio."
  (require 'omnivox-voices)
  (let* ((process (make-pipe-process :name "aural-native-wire-test" :noquery t))
         (tts-speaker-process process)
         (tts-notify-process (and (eq (plist-get arguments :lane) 'notification) process))
         (tts-program "omnivox") (tts-quiet nil) (tts-stop-immediately nil)
         (tts-handle-unicode nil) (tts-caps nil) (voice-lock-mode t)
         (tts-chunk-separator-syntax ".>)$\"") (tts-punctuation-mode 'none)
         (emacsvox-pronounce-table nil)
         (tts-get-voice-command (lambda (_voice) ""))
         (tts-voice-capabilities-function
          (lambda () '(:adapter omnivox
                       :dimensions (rate-offset average-pitch pitch-range stress richness)
                       :post-synthesis-dimensions
                       (gain low-pass high-pass pan reverb echo chorus))))
         writes submission)
    (unwind-protect
        (progn
          (process-put process emacsvox-aural--structured-timeline-process-property 3)
          (process-put process emacsvox-aural--relative-rate-process-property t)
          (process-put process tts--tracked-playback-completion-property t)
          (cl-letf (((symbol-function 'process-send-string)
                     (lambda (_process command) (push command writes)))
                    ((symbol-function 'tts-voice-reset-code) (lambda () "")))
            (setq submission (apply #'emacsvox-aural-submit text arguments))
            (emacsvox-aural-flush-pending-deliveries process))
          (let* ((wire (apply #'concat (nreverse writes)))
                 (timeline
                  (when (string-match "emacsvox_timeline {\\([^}]+\\)}" wire)
                    (json-parse-string
                     (decode-coding-string
                      (base64-decode-string (match-string 1 wire)) 'utf-8)
                     :object-type 'plist :array-type 'list))))
            (list :wire wire :timeline timeline :submission submission)))
      (tts--cancel-process-tracked-dispatches process 'cancelled)
      (delete-process process))))

(ert-deftest emacsvox-aural-native-rule-rich-style-reaches-final-wire ()
  "Inline relative rate and every effect survive rule resolution to delivery."
  (emacsvox-test--with-transport-scheme
    (setq emacsvox-aural-session-rules
          '((:id rich-style :match (:role heading)
             :render (:content (:voice (:average-pitch 6 :rate-offset 4 :gain 3
                                        :low-pass 4 :high-pass 5 :pan 6
                                        :reverb 7 :echo 8 :chorus 9))))))
    (let* ((result (emacsvox-test--capture-native-timeline "Heading" :facts '(:role heading)))
           (timeline (plist-get result :timeline))
           (span (car (plist-get timeline :spans)))
           (effects (plist-get (plist-get span :effects) :style)))
      (should timeline)
      (should (= (plist-get span :rate_offset) 4))
      (dolist (entry `((:gain . 0.3) (:low_pass . ,(/ 4.0 9.0))
                       (:high_pass . ,(/ 5.0 9.0)) (:pan . 0.625)
                       (:reverb . ,(/ 7.0 9.0)) (:echo . ,(/ 8.0 9.0))
                       (:chorus . 1.0)))
        (should (= (plist-get effects (car entry)) (cdr entry)))))))

(ert-deftest emacsvox-aural-native-cue-timing-reaches-final-wire ()
  "Saved cue rules preserve all three timing choices through final delivery."
  (emacsvox-test--with-transport-scheme
    (let ((file (make-temp-file "emacsvox-cue-timing-"))
          (emacsvox-use-icons t))
      (unwind-protect
          (dolist (timing '((:before nil "overlay" "before")
                            (:before insert "insert" "before")
                            (:before overlay "overlay" "before")
                            (:after overlay "overlay" "after")))
            (setq emacsvox-aural-user-rules
                  (list (list :id 'timed-cue :match '(:role heading)
                              :render
                              (list (nth 0 timing)
                                    (list (append
                                           '(:id movement :kind cue :cue large-movement)
                                           (when (nth 1 timing)
                                             (list :audio-mode (nth 1 timing)))))))))
            (emacsvox-aural-save-user-data file)
            (setq emacsvox-aural-user-rules nil)
            (emacsvox-aural-load-user-data file)
            (let* ((result (emacsvox-test--capture-native-timeline
                            "Heading" :facts '(:role heading)))
                   (timeline (plist-get result :timeline))
                   (audio (seq-filter
                           (lambda (action) (equal (plist-get action :type) "audio"))
                           (plist-get timeline :actions))))
              (should (= 1 (length audio)))
              (should (equal (plist-get (car audio) :mode) (nth 2 timing)))
              (should (equal (plist-get (car audio) :position)
                             (list :position "span_boundary" :span_id 1
                                   :affinity (nth 3 timing))))
              (should (equal (plist-get (car (plist-get timeline :spans)) :text)
                             "Heading"))))
        (delete-file file)
        (when (file-exists-p (concat file "~"))
          (delete-file (concat file "~")))))))

(ert-deftest emacsvox-aural-inserted-cue-legacy-fallback ()
  "Legacy delivery retains speech and warns; exact previews cannot fake waiting."
  (dolist (structured '(nil t))
    (let* ((process (make-pipe-process :name "cue-fallback-test" :noquery t))
           (tts-speaker-process process)
           (emacsvox-aural-submission-delivery-policy nil)
           (plan (emacsvox-aural--make-concrete-plan
                  :before (list (emacsvox-aural--make-concrete-action
                                 :id 'movement :kind 'cue :cue 'large-movement
                                 :resource "/tmp/movement.ogg" :audio-mode 'insert))
                  :content (emacsvox-aural--make-concrete-content :speak t :text "Heading")
                  :context '(:icons-enabled t)))
           writes warnings)
      (unwind-protect
          (progn
            (when structured
              (process-put process emacsvox-aural--structured-timeline-process-property 3))
            (cl-letf (((symbol-function 'process-send-string)
                       (lambda (_process command) (push command writes)))
                      ((symbol-function 'tts-voice-reset-code) (lambda () ""))
                      ((symbol-function 'display-warning)
                       (lambda (&rest args) (push args warnings))))
              (cl-labels
                  ((deliver ()
                     (emacsvox-aural-call-with-delivery-transaction
                      process
                      (lambda ()
                        (emacsvox-aural-queue-concrete-plan plan)
                        ;; An opaque command forces a negotiated worker back
                        ;; to legacy delivery too.
                        (when structured
                          (emacsvox-aural-delivery-send process "c {opaque}\n"))
                        (tts--protocol-dispatch)))))
                (deliver)
                (let ((wire (apply #'concat (reverse writes))))
                  (should (string-match-p "Heading" wire))
                  (should-not (string-match-p "movement.ogg\\|emacsvox_timeline" wire)))
                (should (= 1 (length warnings)))
                (setq writes nil)
                (let ((emacsvox-aural--exact-cue-preview t))
                  (should-error (deliver) :type 'user-error))
                (should-not writes)
                (should (= 1 (length warnings))))))
        (delete-process process)))))

(ert-deftest emacsvox-aural-native-saved-style-matches-voice-previews ()
  "Edited values survive saving and agree in the common editor, Workbench and final wire."
  (require 'emacsvox-aural-voice-workbench)
  (require 'omnivox-voices)
  (require 'emacsvox-aural-voice-editor)
  (emacsvox-test--with-transport-scheme
    (let* ((directory (make-temp-file "emacsvox-style-consumers-" t))
           (emacsvox-aural-schemes-file (expand-file-name "styles.el" directory))
           (emacsvox-aural-routing-profiles-file (expand-file-name "routing.el" directory))
           (emacsvox-aural-routing-profile-registry (make-hash-table :test #'eq))
           (emacsvox-aural-routing--choice-sets nil)
           (emacsvox-aural-voice-drafts--registry (make-hash-table :test #'equal))
           (emacsvox-aural-voice-editor--contexts (make-hash-table :test #'equal))
           (emacsvox-aural-voice-drafts--changed-hook nil)
           (emacsvox-aural-voice-palette-registry
            (emacsvox-aural--built-in-voice-palette-registry))
           (emacsvox-aural-profile-registry (make-hash-table :test #'eq))
           (emacsvox-aural-voice-palette-override 'consumer-test)
           (emacsvox-aural-voice-palette-changed-hook nil)
           (emacsvox-aural-active-routing-profile nil)
           (omnivox-average-pitch-contrast 1.0)
           (initial '(:family nil :average-pitch nil :pitch-range nil
                      :stress nil :richness nil))
           ;; Independent stored and wire expectations, not generated from metadata.
           (expected-style
            '(:family nil :average-pitch 0 :pitch-range 3 :stress 6 :richness 9
              :gain 5 :low-pass 7 :high-pass 4 :pan 5
              :reverb 1 :echo 2 :chorus 3 :rate-offset -4))
           (expected-acss
            (list :average-pitch 0.0 :pitch-range (/ 3.0 9.0)
                  :stress (/ 6.0 9.0) :richness 1.0))
           (expected-effects
            (list :gain 0.5 :low-pass (/ 7.0 9.0) :high-pass (/ 4.0 9.0)
                  :pan 0.5 :reverb (/ 1.0 9.0) :echo (/ 2.0 9.0) :chorus (/ 3.0 9.0)))
           editor-preview workbench-preview)
      (unwind-protect
          (progn
            (emacsvox-aural-register-voice-palette-data
             (list :schema-version 3 :routing 'owned :id 'consumer-test :summary "Consumer parity"
                   :parent 'acss-default :entries (list (list 'bolden :style initial :choices nil))))
            (with-temp-buffer
              (emacsvox-aural-voice-editor-mode)
              (setq emacsvox-aural-voice-editor--context
                    (emacsvox-aural-voice-editor--context-for 'consumer-test 'bolden))
              (emacsvox-aural-voice-editor--put :buffer (current-buffer))
              (emacsvox-aural-voice-editor--put :automatic-sample nil)
              (cl-letf (((symbol-function 'tts-speak) #'ignore)
                        ((symbol-function 'tts-preview-voices)
                         (lambda (entries &optional _callback) (setq editor-preview (car entries)))))
                (dolist (input '((average-pitch . 0) (pitch-range . 3) (stress . 6)
                                 (richness . 9) (gain . 5) (low-pass . 2) (high-pass . 4)
                                 (pan . 5) (reverb . 1) (echo . 2) (chorus . 3) (rate-offset . -4)))
                  (emacsvox-aural-voice-editor--set (car input) (cdr input)))
                (should (equal (plist-get (emacsvox-aural-voice-editor--working) :definition) expected-style))
                (emacsvox-aural-voice-editor-play)
                (emacsvox-aural-voice-editor-save-to-collection)))
            ;; Read the actual saved file, discard the live entry, and register its data.
            (let* ((data (emacsvox-aural-read-user-data emacsvox-aural-schemes-file))
                   (palette (car (plist-get data :voice-palettes))))
              (should (equal (plist-get (cdr (assq 'bolden (plist-get palette :entries)))
                                         :style)
                             expected-style))
              (remhash 'consumer-test emacsvox-aural-voice-palette-registry)
              (emacsvox-aural-register-voice-palette-data palette))
            (let ((snapshot (plist-get (emacsvox-aural-voice-editing--snapshot 'consumer-test 'bolden) :snapshot)))
              (should (equal (plist-get snapshot :definition) expected-style))
              (should (= (emacsvox-aural-voice-tuner--control-value
                          'low-pass (plist-get (plist-get snapshot :definition) :low-pass)) 2)))
            (with-temp-buffer
              (emacsvox-aural-voice-workbench-mode)
              (setq emacsvox-aural-voice-workbench-view 'logical
                    emacsvox-aural-voice-workbench-staged-profile
                    (emacsvox-aural-voice-runtime--profile))
              (should (equal (emacsvox-aural-voice-workbench--palette-aliases "voice-bolden")
                             '("bolden")))
              (let ((inhibit-read-only t))
                (insert (propertize "bolden\n" 'tabulated-list-id "voice-bolden"))
                (goto-char (point-min)))
              (cl-letf (((symbol-function 'tts-preview-voices)
                         (lambda (entries _callback) (setq workbench-preview (car entries)))))
                (emacsvox-aural-voice-workbench-preview)))
            (dolist (preview (list editor-preview workbench-preview))
              (should (equal (plist-get preview :acss) expected-acss))
              (should (equal (plist-get preview :effects) expected-effects))
              (should (= (plist-get preview :rate-offset) -4)))
            (let* ((result (emacsvox-test--capture-native-timeline
                            (propertize "Sample" 'personality 'voice-bolden)
                            :facts '(:role heading)))
                   (span (car (plist-get (plist-get result :timeline) :spans))))
              (should (equal (plist-get span :acss)
                             (list :average_pitch 0.0 :pitch_range (/ 3.0 9.0)
                                   :stress (/ 6.0 9.0) :richness 1.0)))
              (should (= (plist-get span :rate_offset) -4))
              (should (equal (plist-get (plist-get span :effects) :style)
                             (list :gain 0.5 :low_pass (/ 7.0 9.0) :high_pass (/ 4.0 9.0)
                                   :pan 0.5 :reverb (/ 1.0 9.0) :echo (/ 2.0 9.0)
                                   :chorus (/ 3.0 9.0))))))
        (delete-directory directory t)))))

(ert-deftest emacsvox-aural-native-voice-fields-preserve-zero-and-omission ()
  "Distinct ACSS values reach both adapter mappings; nil effects stay absent."
  (require 'omnivox-voices)
  (emacsvox-test--with-transport-scheme
    (let ((omnivox-average-pitch-contrast 1.0))
      (setq emacsvox-aural-session-rules
            '((:id fields :match (:role heading)
               :render (:content (:voice (:average-pitch 0 :pitch-range 3
                                          :stress 6 :richness 9 :rate-offset 0
                                          :gain 0 :pan nil))))))
      (let* ((result (emacsvox-test--capture-native-timeline "Heading" :facts '(:role heading)))
             (span (car (plist-get (plist-get result :timeline) :spans)))
             (expected (list :average_pitch 0.0 :pitch_range (/ 1.0 3.0)
                             :stress (/ 2.0 3.0) :richness 1.0)))
        (should span)
        (should (equal (plist-get span :acss) expected))
        (should
         (equal (omnivox--portable-style-acss
                 '(:average-pitch 0 :pitch-range 3 :stress 6 :richness 9))
                expected))
        (should (equal (omnivox--portable-style-acss '(:average-pitch nil :richness 0))
                       '(:richness 0.0)))
        (should-not (plist-member span :rate_offset))
        (should (equal (plist-get (plist-get span :effects) :style) '(:gain 0.0)))))))

(ert-deftest emacsvox-aural-native-suppression-preserves-surviving-effects ()
  "Inaudible runs do not downgrade other runs or lose their boundary actions."
  (dolist (with-actions '(nil t))
    (dolist (position '(before between after))
      (emacsvox-test--with-transport-scheme
        (setq emacsvox-aural-session-rules
              (append
               '((:id styled :match (:role heading)
                  :render (:content (:voice telephone)))
                 (:id hidden-positioned :match (:role heading :level 9)
                  :render (:before ((:id positioned-only :kind tone :pitch 900
                                     :duration 10 :anchor run)))))
               (when with-actions
                 '((:id silent-boundaries :match (:legacy-personality inaudible)
                    :render
                    (:before ((:id cue :kind cue :cue item :anchor run))
                     :after ((:id pause :kind pause :duration 20 :anchor run)
                             (:id tone :kind tone :pitch 500 :duration 30
                              :anchor run))))))))
        (let* ((hidden (propertize "hidden" 'personality 'inaudible
                                   emacsvox-aural-positioned-facts-property
                                   '((:role heading :level 9))))
               (text (pcase position
                       ('before (concat hidden "visible"))
                       ('between (concat "first" hidden "second"))
                       ('after (concat "visible" hidden))))
               (result (emacsvox-test--capture-native-timeline text :facts '(:role heading)))
               (timeline (plist-get result :timeline))
               (spans (plist-get timeline :spans))
               (actions (plist-get timeline :actions))
               (effects (plist-get (plist-get (car spans) :effects) :style)))
          (should timeline)
          (should-not (string-match-p "q {" (plist-get result :wire)))
          (should-not (string-match-p "hidden" (mapconcat
                                                (lambda (span) (plist-get span :text))
                                                spans "")))
          (should (= (plist-get effects :low_pass) (/ 5.0 9.0)))
          (should (= (plist-get effects :high_pass) (/ 5.0 9.0)))
          (dolist (kind '("audio" "silence" "tone"))
            (let ((selected (seq-filter
                             (lambda (action) (equal (plist-get action :type) kind))
                             actions)))
              (should (= (length selected) (if with-actions 1 0)))
              (when with-actions
                (should (equal (plist-get (plist-get (car selected) :position) :affinity)
                               (if (eq position 'after) "after" "before")))))))))))

(ert-deftest emacsvox-aural-native-history-inspects-and-remaps-later-parts ()
  "Exact explanation and both remappers reach later retained speech and cues."
  (require 'emacsvox-aural-tools)
  (require 'emacsvox-aural-editor)
  (emacsvox-test--with-transport-scheme
    (setq emacsvox-aural-session-rules
          '((:id later-part :match (:role heading :level 2)
             :render
             (:before ((:id label :kind speech :text "UNIQUE LATER LABEL" :anchor run))
              :content (:voice telephone :volume 0.5)
              :after ((:id cue :kind cue :cue select-object :anchor run))))))
    (let* ((text (concat (propertize "First" emacsvox-aural-facts-property
                                    '(:role heading :level 1))
                         (propertize "Second" emacsvox-aural-facts-property
                                     '(:role heading :level 2))))
           (result (emacsvox-test--capture-native-timeline text))
           (record (emacsvox-aural-last-presentation))
           (explanation (emacsvox-aural-explain-record record))
           opened)
      (should (plist-get result :timeline))
      (should (= (length (emacsvox-aural-presentation-record-effective-plans record)) 2))
      (save-window-excursion
        (let ((summary (emacsvox-aural-explanation-display explanation)))
          (should (string-match-p "UNIQUE LATER LABEL" summary))
          (with-current-buffer "*Help*"
            (should (string-match-p "UNIQUE LATER LABEL" (buffer-string)))
            (should (string-match-p "telephone" (buffer-string)))
            (should (string-match-p "Backend degradation:.*unsupported-volume"
                                    (buffer-string))))))
      (cl-letf (((symbol-function 'emacsvox-aural-preview-play-cues) #'ignore)
                ((symbol-function 'emacsvox-aural-ui-speak) #'ignore)
                ((symbol-function 'tts-speak) #'ignore)
                ((symbol-function 'completing-read)
                 (lambda (prompt collection &rest _)
                   (cond ((string-prefix-p "Which part" prompt) (caar (last collection)))
                         ((string-prefix-p "Change" prompt) "suppress it")
                         ((string-prefix-p "Keep" prompt) "this Emacs session")
                         ((string-prefix-p "Voice for" prompt) "default")
                         (t (ert-fail (format "Unexpected prompt: %s" prompt))))))
                ((symbol-function 'emacsvox-aural-editor-open-prefilled-rule)
                 (lambda (_scope rule _source) (push rule opened))))
        (emacsvox-aural-remap-earcon-at-point record)
        (emacsvox-aural-remap-voice-at-point record))
      (should (= (length opened) 2))
      (dolist (rule opened)
        (should (= (plist-get (plist-get rule :match) :level) 2))))))

(defun emacsvox-test--transport-context (&optional mode)
  "Return a minimal presentation context for MODE."
  (list
   :mode (or mode 'text-mode)
   :mode-lineage (list (or mode 'text-mode))
   :occasion 'navigation))

(defun emacsvox-test--transport-adapter-command (personality)
  "Return the mock adapter command for PERSONALITY.

Loaded `defvoice' personalities resolve through their ACSS-backed value."
  (format
   "<%s>"
   (if (boundp personality)
       (symbol-value personality)
     personality)))

(defun emacsvox-test--concrete-plans-in (text)
  "Return consecutive concrete aural plans carried by TEXT."
  (let ((position 0)
        plans)
    (while (< position (length text))
      (push (emacsvox-aural-concrete-plan-at position text) plans)
      (setq
       position
       (next-single-property-change
        position emacsvox-aural-concrete-plan-property
        text (length text))))
    (nreverse plans)))

(defun emacsvox-test--concrete-runs-in (text)
  "Return structured transport runs carried by prepared TEXT."
  (let ((position 0)
        runs)
    (while (< position (length text))
      (let ((next
             (next-single-property-change
              position emacsvox-aural-concrete-plan-property
              text (length text))))
        (push
         (list
          (emacsvox-aural-concrete-plan-at position text)
          (substring-no-properties text position next)
          nil)
         runs)
        (setq position next)))
    (nreverse runs)))

(defun emacsvox-test--decode-multipart-timeline (commands)
  "Decode multipart timeline COMMANDS and return payload metadata.

COMMANDS may be a list of complete protocol commands or one combined process
write.  State synchronization lines in a combined write are ignored."
  (let* ((lines
          (if (stringp commands)
              (split-string commands "\n" t)
            (cl-mapcan
             (lambda (command)
               (split-string command "\n" t))
             commands)))
         (parts
          (seq-filter
           (lambda (line)
             (string-prefix-p "emacsvox_timeline_part " line))
           lines)))
    (unless parts
      (error "No multipart timeline commands in %S" commands))
    (let* ((first (split-string (car parts) " " t))
           (version (string-to-number (nth 1 first)))
           (generation (string-to-number (nth 2 first)))
           (dispatch-id (string-to-number (nth 3 first)))
           (part-count (string-to-number (nth 5 first)))
           (decoded-bytes (string-to-number (nth 6 first)))
           encoded)
      (unless (= (length parts) part-count)
        (error "Expected %d parts, received %d" part-count (length parts)))
      (cl-loop
       for line in parts
       for expected-index from 0
       for fields = (split-string line " " t)
       do
       (unless
           (and
            (= (length fields) 8)
            (= (string-to-number (nth 1 fields)) version)
            (= (string-to-number (nth 2 fields)) generation)
            (= (string-to-number (nth 3 fields)) dispatch-id)
            (= (string-to-number (nth 4 fields)) expected-index)
            (= (string-to-number (nth 5 fields)) part-count)
            (= (string-to-number (nth 6 fields)) decoded-bytes))
         (error "Inconsistent multipart timeline command: %s" line))
       (setq encoded (concat encoded (nth 7 fields))))
      (let* ((payload (base64-decode-string encoded))
             (decoded (decode-coding-string payload 'utf-8))
             (envelope
              (json-parse-string
               decoded :object-type 'plist :array-type 'list)))
        (unless (= (string-bytes payload) decoded-bytes)
          (error "Declared %d decoded bytes, received %d"
                 decoded-bytes (string-bytes payload)))
        (list
         :version version
         :generation generation
         :dispatch-id dispatch-id
         :part-count part-count
         :decoded-bytes decoded-bytes
         :encoded encoded
         :envelope envelope)))))

(ert-deftest emacsvox-aural-source-text-property-ignores-aliases ()
  "Source capture distinguishes actual properties from character aliases."
  (let ((text (propertize "face" 'face 'font-lock-comment-face)))
    (with-temp-buffer
      (setq-local char-property-alias-alist '((personality face)))
      (should
       (eq
        (get-text-property 0 'personality text)
        'font-lock-comment-face))
      (should-not
       (emacsvox-aural-source-text-property
        0 'personality text)))))

(ert-deftest emacsvox-aural-source-call-with-submission-freezes-boundary ()
  "The shared source boundary captures once and preserves nested intent."
  (let (captures observed)
    (cl-letf
        (((symbol-function 'emacsvox-aural-capture-context)
          (lambda (module occasion)
            (push (list module occasion) captures)
            (list :module module :occasion occasion :frozen t))))
      (should
       (eq
        (emacsvox-aural-call-with-submission
         (lambda (&rest arguments)
           (setq
            observed
            (list
             arguments
             emacsvox-aural-submission-facts
             emacsvox-aural-submission-context
             emacsvox-aural-submission-module
             emacsvox-aural-submission-occasion
             emacsvox-aural-submission-lane
             emacsvox-aural-submission-interruption-policy))
           'called)
         :facts '(:role message)
         :module 'notmuch
         :occasion 'navigation
         :arguments '(one two))
        'called)))
    (should (equal captures '((notmuch navigation))))
    (should
     (equal
      observed
      '((one two)
        (:role message)
        (:module notmuch :occasion navigation :frozen t)
        notmuch navigation main lane)))
    (let ((emacsvox-aural-submission-facts '(:role heading))
          (emacsvox-aural-submission-context
           '(:module org :occasion state-change :frozen outer))
          (emacsvox-aural-submission-module 'org)
          (emacsvox-aural-submission-occasion 'state-change)
          (emacsvox-aural-submission-lane 'notification)
          (emacsvox-aural-submission-interruption-policy 'none))
      (setq observed nil)
      (emacsvox-aural-call-with-submission
       (lambda ()
         (setq
          observed
          (list
           emacsvox-aural-submission-facts
           emacsvox-aural-submission-context
           emacsvox-aural-submission-module
           emacsvox-aural-submission-occasion
           emacsvox-aural-submission-lane
           emacsvox-aural-submission-interruption-policy)))
       :facts '(:role message)
       :context '(:module notmuch :occasion navigation)
       :module 'notmuch
       :occasion 'navigation)
      (should
       (equal
        observed
        '((:role heading)
          (:module org :occasion state-change :frozen outer)
          org state-change notification none)))
      (should (equal captures '((notmuch navigation)))))))

(ert-deftest emacsvox-aural-source-assigns-whole-submission-delivery ()
  "Source occasions select delivery policy before transport is involved."
  (dolist
      (case
       '((navigation main lane replaceable speaker)
         (continuous main none ordered nil)
         (state-change main none ordered nil)
         (notification main none ordered nil)))
    (let (observed)
      (emacsvox-aural-call-with-submission
       (lambda ()
         (setq
          observed
          (list
           emacsvox-aural-submission-lane
           emacsvox-aural-submission-interruption-policy
           emacsvox-aural-submission-delivery-policy
           emacsvox-aural-submission-replacement-key)))
       :occasion (car case))
      (should (equal observed (cdr case)))))
  (let (observed)
    (emacsvox-aural-call-with-submission
     (lambda ()
       (setq
        observed
        (list
         emacsvox-aural-submission-lane
         emacsvox-aural-submission-interruption-policy
         emacsvox-aural-submission-delivery-policy
         emacsvox-aural-submission-replacement-key)))
     :occasion 'notification
     :lane 'notification
     :delivery-policy 'urgent
     :replacement-key 'ignored)
    (should (equal observed '(notification none urgent nil))))
  (should-error
   (emacsvox-aural-call-with-submission #'ignore :lane 'background)
   :type 'error)
  (should-error
   (emacsvox-aural-call-with-submission
    #'ignore :interruption-policy 'global)
   :type 'error))

(ert-deftest emacsvox-aural-source-enclosing-delivery-is-authoritative ()
  "Nested compatibility helpers cannot replace outer delivery intent."
  (let (observed)
    (emacsvox-aural-call-with-submission
     (lambda ()
       (emacsvox-aural-call-with-submission
        (lambda ()
          (setq
           observed
           (list
            emacsvox-aural-submission-delivery-policy
            emacsvox-aural-submission-replacement-key)))
        :occasion 'state-change
        :delivery-policy 'ordered
        :replacement-key 'inner))
     :occasion 'navigation
     :delivery-policy 'replaceable
     :replacement-key 'outer)
    (should (equal observed '(replaceable outer))))
  (should-error
   (emacsvox-aural-call-with-submission
   #'ignore :delivery-policy 'eventually)
   :type 'error))

(ert-deftest emacsvox-aural-delivery-replaces-complete-navigation-payloads ()
  "A burst sends only its newest complete speech and cue transaction."
  (let ((emacsvox-aural--pending-deliveries
        (make-hash-table :test #'equal))
        (emacsvox-aural--delivery-sequence 0)
        timers
        writes)
    (cl-letf
        (((symbol-function 'process-send-string)
          (lambda (process command)
            (push (list process command) writes)))
         ((symbol-function 'run-with-idle-timer)
          (lambda (_delay _repeat function &rest arguments)
            (let ((timer (list function arguments)))
              (push timer timers)
              timer)))
         ((symbol-function 'cancel-timer) #'ignore))
      (let ((emacsvox-aural-submission-delivery-policy 'replaceable)
            (emacsvox-aural-submission-replacement-key 'speaker)
            (tts-speaker-process 'speech))
        (emacsvox-aural-call-with-delivery-transaction
         'speech
         (lambda ()
           (emacsvox-aural-delivery-send 'speech "a first.ogg\n")
           (tts--protocol-queue-text "first")
           (tts--protocol-dispatch)))
        (emacsvox-aural-call-with-delivery-transaction
         'speech
         (lambda ()
           (emacsvox-aural-delivery-send 'speech "a latest.ogg\n")
           (tts--protocol-queue-text "latest")
           (tts--protocol-dispatch))))
      (should-not writes)
      (should (= (hash-table-count emacsvox-aural--pending-deliveries) 1))
      (should (= (length timers) 2))
      (emacsvox-aural-flush-pending-deliveries 'speech)
      (should
       (equal
        (nreverse writes)
        '((speech "a latest.ogg\nq {latest }\nd\n")))))))

(ert-deftest emacsvox-aural-empty-native-delivery-preserves-pending-work ()
  "A native transaction with no output cannot cancel accepted feedback."
  (let ((emacsvox-aural--pending-deliveries
         (make-hash-table :test #'equal))
        (emacsvox-aural--delivery-sequence 0))
    (cl-letf
        (((symbol-function 'run-with-idle-timer)
          (lambda (&rest _arguments) 'timer))
         ((symbol-function 'cancel-timer) #'ignore))
      (let ((emacsvox-aural-submission-delivery-policy 'replaceable)
            (emacsvox-aural-submission-replacement-key 'speaker)
            (tts-speaker-process 'speech))
        (emacsvox-aural-call-with-delivery-transaction
         'speech
         (lambda ()
           (tts--protocol-queue-text "accepted navigation")
           (tts--protocol-dispatch))))
      (should (= (hash-table-count emacsvox-aural--pending-deliveries) 1))
      (let ((emacsvox-aural-submission-controls-interruption t)
            (emacsvox-aural-submission-delivery-policy 'urgent))
        (emacsvox-aural-call-with-delivery-transaction 'speech #'ignore))
      (should (= (hash-table-count emacsvox-aural--pending-deliveries) 1)))))

(ert-deftest emacsvox-aural-suppresses-delivery-during-server-negotiation ()
  "A pending server cannot receive or partially execute an aural transaction."
  (let ((process
         (make-pipe-process
          :name "emacsvox-aural-negotiation-test" :buffer nil :noquery t))
        invoked
        writes)
    (unwind-protect
        (cl-letf
            (((symbol-function 'process-send-string)
              (lambda (_process command) (push command writes))))
          (emacsvox-aural-set-delivery-readiness process 'pending)
          (should-not
           (emacsvox-aural-call-with-delivery-transaction
            process
            (lambda ()
              (setq invoked t)
              (emacsvox-aural-delivery-send process "d\n")
              'executed)))
          (should-not invoked)
          (should-not writes)
          (emacsvox-aural-set-delivery-readiness process 'ready)
          (should
           (eq
            (emacsvox-aural-call-with-delivery-transaction
             process
             (lambda ()
               (setq invoked t)
               (emacsvox-aural-delivery-send process "d\n")
               'executed))
            'executed))
          (should invoked)
          (should (equal writes '("d\n"))))
      (delete-process process))))

(ert-deftest emacsvox-aural-delivery-frames-windows-replaceable-payload ()
  "Framing carries one UTF-8-safe generation and complete protocol packet."
  (let ((emacsvox-aural--pending-deliveries
         (make-hash-table :test #'equal))
        (emacsvox-aural--delivery-sequence 0)
        writes)
    (cl-letf
        (((symbol-function 'processp)
          (lambda (process) (eq process 'speech)))
         ((symbol-function 'process-name) (lambda (_process) "speech"))
         ((symbol-function 'process-live-p)
          (lambda (process) (eq process 'speech)))
         ((symbol-function 'process-get)
          (lambda (process property)
            (and
             (eq process 'speech)
             (eq
              property
              emacsvox-aural--framed-delivery-process-property))))
         ((symbol-function 'process-send-string)
          (lambda (process command)
            (push (list process command) writes)))
         ((symbol-function 'run-with-idle-timer)
          (lambda (&rest _arguments) 'timer))
         ((symbol-function 'cancel-timer) #'ignore))
      (let ((emacsvox-aural-submission-delivery-policy 'replaceable)
            (emacsvox-aural-submission-replacement-key 'speaker)
            (tts-speaker-process 'speech))
        (emacsvox-aural-call-with-delivery-transaction
         'speech
         (lambda ()
           (tts--protocol-queue-text "café 日本")
           (tts--protocol-dispatch))))
      (emacsvox-aural-flush-pending-deliveries 'speech))
    (let ((wire (cadar writes)))
      (should
       (string-match
        "\\`emacsvox_tx 1 {\\([^}]+\\)}\n\\'" wire))
      (should
       (equal
        (decode-coding-string
         (base64-decode-string (match-string 1 wire)) 'utf-8)
        "q {café 日本 }\nd\n")))))

(defun emacsvox-test--effect-transition-runs ()
  "Return runs exercising effects across silent content and boundary speech."
  (let ((runs
         (mapcar
          (lambda (entry)
            (pcase-let ((`(,text ,speak ,style) entry))
              (list (emacsvox-aural--make-concrete-plan
                     :content (emacsvox-aural--make-concrete-content
                               :text text :speak speak :voice-style style)
                     :context '(:icons-enabled nil))
                    text nil)))
          '(("plain" t nil) ("one" t (:gain 0))
            ("hidden" nil (:gain 9)) ("" t (:gain 9))
            ("two" t (:gain 0)) ("three" t (:gain 9))
            ("hidden boundary" nil nil) ("four" t nil) ("five" t nil)))))
    (setf (emacsvox-aural-concrete-plan-before (car (nth 2 runs)))
          (list (emacsvox-aural--make-concrete-action
                 :id 'quiet :kind 'pause :duration 20 :anchor 'run :source 'test))
          (emacsvox-aural-concrete-plan-before (car (nth 6 runs)))
          (list (emacsvox-aural--make-concrete-action
                 :id 'label :kind 'speech :text "label" :voice-style '(:gain 9)
                 :anchor 'object :source 'test)))
    ;; Suppressed positioned actions must not advance effects or be validated.
    (setcdr (nthcdr 2 (nth 2 runs)) '(((:utf8-offset 999 :actions nil))))
    runs))

(defun emacsvox-test--effect-transition-envelope (generation dispatch-id)
  "Return the independently specified expected envelope for the effect runs."
  (list
   :protocol_version 3 :generation generation :dispatch_id dispatch-id
   :delivery_policy "ordered"
   :spans
   [(:id 1 :text "plain" :logical_voice_id :null :acss #s(hash-table test equal) :effects (:mode "retain"))
    (:id 2 :text "one" :logical_voice_id :null :acss #s(hash-table test equal)
     :effects (:mode "replace" :state_id "emacsvox.effects.2" :style (:gain 0.0)))
    (:id 3 :text "two" :logical_voice_id :null :acss #s(hash-table test equal) :effects (:mode "retain"))
    (:id 4 :text "three" :logical_voice_id :null :acss #s(hash-table test equal)
     :effects (:mode "replace" :state_id "emacsvox.effects.4" :style (:gain 1.0)))
    (:id 5 :text "label" :logical_voice_id :null :acss #s(hash-table test equal) :effects (:mode "retain"))
    (:id 6 :text "four" :logical_voice_id :null :acss #s(hash-table test equal) :effects (:mode "end"))
    (:id 7 :text "five" :logical_voice_id :null :acss #s(hash-table test equal) :effects (:mode "retain"))]
   :actions
   [(:id "action.1" :position (:position "span_boundary" :span_id 3 :affinity "before")
     :lifecycle_anchor "run" :type "silence" :duration_ms 20)
    (:id "semantic.2" :position (:position "span_boundary" :span_id 3 :affinity "before")
     :lifecycle_anchor "run" :type "semantic_event")
    (:id "semantic.3" :position (:position "span_boundary" :span_id 5 :affinity "before")
     :lifecycle_anchor "object" :type "semantic_event")]))

(ert-deftest emacsvox-aural-preparation-effects-preserve-complete-timeline ()
  "Silent content does not advance effects; boundary speech and actions survive."
  :tags '(delivery-preparation)
  (let* ((emacsvox-aural-submission-delivery-policy nil)
         (runs (emacsvox-test--effect-transition-runs))
         (before (copy-tree runs t))
         (built (emacsvox-aural--build-structured-timeline 7 19 runs)))
    (should (equal (json-serialize (car built))
                   (json-serialize (emacsvox-test--effect-transition-envelope 7 19))))
    (should (equal (cadr built)
                   '(("action.1" :id quiet :kind pause :anchor run :source test
                      :cue nil :tone nil :audio-mode nil)
                     ("semantic.2" :id quiet :kind pause :anchor run :source test
                      :cue nil :tone nil :audio-mode nil)
                     ("semantic.3" :id label :kind speech :anchor object :source test
                      :cue nil :tone nil :audio-mode nil))))
    (should (equal runs before))))

(ert-deftest emacsvox-aural-preparation-effects-reach-final-write-once ()
  "The complete effect sequence reaches one registered, serialized write."
  :tags '(delivery-preparation)
  (let* ((process (make-pipe-process :name "aural-effect-wire-test" :noquery t))
         (tts-speaker-process process)
         (tts--tracked-dispatch-sequence 40)
         (tts--tracked-dispatches (make-hash-table :test #'eql))
         (tts--marker-dispatches (make-hash-table :test #'eql))
         (tts--marker-event-function #'ignore)
         (tts--tracked-completion-function #'ignore)
         (emacsvox-aural--delivery-sequence 0)
         (emacsvox-aural-submission-delivery-policy nil)
         (emacsvox-aural-presentation-history nil)
         writes identifier)
    (unwind-protect
        (progn
          (process-put process emacsvox-aural--structured-timeline-process-property 3)
          (process-put process tts--tracked-playback-completion-property t)
          (process-put process tts--marker-playback-events-property t)
          (cl-letf (((symbol-function 'process-send-string)
                     (lambda (owner wire) (push (list owner wire) writes)))
                    ((symbol-function 'tts-voice-reset-code) (lambda () "")))
            (setq identifier
                  (emacsvox-aural-call-with-delivery-transaction
                   process
                   (lambda ()
                     (emacsvox-aural-queue-concrete-runs
                      (emacsvox-test--effect-transition-runs))
                     (tts--protocol-dispatch)))))
          (should (= identifier 41))
          (should (= (hash-table-count tts--tracked-dispatches) 1))
          (should (= (hash-table-count tts--marker-dispatches) 1))
          (should (gethash identifier tts--tracked-dispatches))
          (should (gethash identifier tts--marker-dispatches))
          (should
           (equal writes
                  (list (list process
                              (format "emacsvox_timeline {%s}\n"
                                      (base64-encode-string
                                       (encode-coding-string
                                        (json-serialize
                                         (emacsvox-test--effect-transition-envelope 1 41))
                                        'utf-8 t)
                                       t)))))))
      (when identifier (tts-cancel-tracked-dispatch identifier))
      (delete-process process))))

(ert-deftest emacsvox-aural-preparation-delivery-policy-contract ()
  "Delivery policy preserves defaults, key spellings, and rejection diagnostics."
  :tags '(delivery-preparation)
  (dolist (fixture
           `((nil ignored (:delivery_policy "ordered"))
             (ordered "" (:delivery_policy "ordered"))
             (urgent nil (:delivery_policy "urgent"))
             (replaceable navigation (:delivery_policy "replaceable" :replacement_key "navigation"))
             (replaceable "café" (:delivery_policy "replaceable" :replacement_key "café"))
             (replaceable (navigation 7) (:delivery_policy "replaceable" :replacement_key "(navigation 7)"))
             (replaceable ,(make-string 128 ?x)
                          (:delivery_policy "replaceable" :replacement_key ,(make-string 128 ?x)))
             (replaceable ,(make-string 64 ?é)
                          (:delivery_policy "replaceable" :replacement_key ,(make-string 64 ?é)))))
    (pcase-let ((`(,emacsvox-aural-submission-delivery-policy
                  ,emacsvox-aural-submission-replacement-key ,expected) fixture))
      (should (equal (emacsvox-aural--timeline-delivery-fields) expected))))
  (dolist (fixture
           `((invalid nil "Unsupported aural delivery policy: invalid")
             (replaceable nil "Replaceable aural delivery requires a replacement key")
             (replaceable "" "Aural replacement key must contain 1 to 128 UTF-8 bytes")
             (replaceable ,(make-string 129 ?x) "Aural replacement key must contain 1 to 128 UTF-8 bytes")
             (replaceable ,(concat (make-string 64 ?é) "x")
                          "Aural replacement key must contain 1 to 128 UTF-8 bytes")))
    (pcase-let ((`(,emacsvox-aural-submission-delivery-policy
                  ,emacsvox-aural-submission-replacement-key ,message) fixture))
      (should (equal (should-error (emacsvox-aural--timeline-delivery-fields))
                     (list 'error message)))))
  (let* ((key (list 'navigation))
         (emacsvox-aural-submission-delivery-policy 'replaceable)
         (emacsvox-aural-submission-replacement-key key)
         (print-circle nil))
    (setcdr key key)
    (should (equal (emacsvox-aural--timeline-delivery-fields)
                   '(:delivery_policy "replaceable" :replacement_key "#1=(navigation . #1#)")))
    (should (eq (cdr key) key))
    (should-not print-circle)))

(ert-deftest emacsvox-aural-preparation-policy-capture-follows-resource-resolution ()
  "A reentrant resource resolver can change the policy before it is captured."
  :tags '(delivery-preparation)
  (let* ((emacsvox-aural-submission-delivery-policy 'ordered)
         (emacsvox-aural-submission-replacement-key nil)
         (plan (emacsvox-aural--make-concrete-plan
                :before (list (emacsvox-aural--make-concrete-action
                               :kind 'cue :resource "/tmp/policy.ogg"))
                :content (emacsvox-aural--make-concrete-content :text "policy" :speak t)
                :context '(:icons-enabled t)))
         (calls 0))
    (cl-letf (((symbol-function 'omnivox-remote-resource)
               (lambda (path)
                 (cl-incf calls)
                 (setq emacsvox-aural-submission-delivery-policy 'replaceable
                       emacsvox-aural-submission-replacement-key 'resolved)
                 path)))
      (let ((envelope (car (emacsvox-aural--build-structured-timeline
                            1 1 (list (list plan "policy" nil))))))
        (should (= calls 1))
        (should (equal (plist-get envelope :delivery_policy) "replaceable"))
        (should (equal (plist-get envelope :replacement_key) "resolved"))))))

(ert-deftest emacsvox-aural-preparation-capabilities-and-policy-have-distinct-capture-points ()
  "Resource work separates per-span capability reads from final policy capture."
  :tags '(delivery-preparation)
  (let* ((process (make-pipe-process :name "aural-capture-order" :noquery t))
         (tts-speaker-process process)
         (emacsvox-aural-submission-delivery-policy 'ordered)
         (emacsvox-aural-submission-replacement-key nil)
         (rate-function (symbol-function 'emacsvox-aural--timeline-rate-offset))
         (policy-function (symbol-function 'emacsvox-aural--timeline-delivery-fields))
         (runs (mapcar
                (lambda (text)
                  (list (emacsvox-aural--make-concrete-plan
                         :content (emacsvox-aural--make-concrete-content
                                   :text text :speak t :voice-style '(:rate-offset 2))
                         :context '(:icons-enabled t)) text nil))
                '("first" "second")))
         events)
    (unwind-protect
        (progn
          (process-put process emacsvox-aural--relative-rate-process-property t)
          (setf (emacsvox-aural-concrete-plan-before (caar runs))
                (list (emacsvox-aural--make-concrete-action
                       :kind 'cue :resource "/tmp/capture-order.ogg")))
          (cl-letf (((symbol-function 'emacsvox-aural--timeline-rate-offset)
                     (lambda (style)
                       (let ((result (funcall rate-function style)))
                         (push (list 'rate result) events)
                         result)))
                    ((symbol-function 'omnivox-remote-resource)
                     (lambda (path)
                       (push 'resource events)
                       (process-put process emacsvox-aural--relative-rate-process-property nil)
                       (setq emacsvox-aural-submission-delivery-policy 'replaceable
                             emacsvox-aural-submission-replacement-key 'resolved)
                       path))
                    ((symbol-function 'emacsvox-aural--timeline-delivery-fields)
                     (lambda () (push 'policy events) (funcall policy-function))))
            (let* ((document (car (emacsvox-aural--build-structured-timeline 1 1 runs)))
                   (spans (plist-get document :spans)))
              (should (equal (nreverse events) '((rate 2) resource (rate nil) policy)))
              (should (= 2 (plist-get (aref spans 0) :rate_offset)))
              (should-not (plist-member (aref spans 1) :rate_offset))
              (should (equal (plist-get document :delivery_policy) "replaceable"))
              (should (equal (plist-get document :replacement_key) "resolved")))))
      (delete-process process))))

(ert-deftest emacsvox-aural-preparation-effect-transition-state-ownership ()
  "Transitions preserve inputs and isolate saved state from replacement output."
  :tags '(delivery-preparation)
  (dolist (fixture
           '((nil nil 1 (:mode "retain"))
             (nil (:gain 0.0) 2
                  (:mode "replace" :state_id "emacsvox.effects.2" :style (:gain 0.0)))
             ((:gain 0.0) (:gain 0.0) 3 (:mode "retain"))
             ((:gain 0.0) (:gain 1.0) 4
              (:mode "replace" :state_id "emacsvox.effects.4" :style (:gain 1.0)))
             ((:gain 1.0) nil 6 (:mode "end"))))
    (pcase-let* ((`(,previous ,effects ,span-id ,expected) (copy-tree fixture))
                 (before (copy-tree (list previous effects)))
                 (result (emacsvox-aural--timeline-effect-transition previous effects span-id)))
      (should (equal (car result) expected))
      (should (equal (list previous effects) before))
      (should (equal (cdr result) effects))
      (cond
       ((equal (plist-get (car result) :mode) "retain")
        (should (eq (cdr result) previous)))
       (effects
        (should-not (eq (cdr result) effects))
        (should (eq (plist-get (car result) :style) effects))
        (setcar (cdr effects) 0.25)
        (should (equal (cdr result) (cadr before))))))))

(ert-deftest emacsvox-aural-preparation-explicit-policy-ignores-submission-state ()
  "Explicit serialization does not read a different ambient submission policy."
  :tags '(delivery-preparation)
  (let ((emacsvox-aural-submission-delivery-policy 'invalid)
        (emacsvox-aural-submission-replacement-key 'ambient))
    (should (equal (emacsvox-aural--encode-timeline-delivery-fields 'replaceable 'explicit)
                   '(:delivery_policy "replaceable" :replacement_key "explicit")))
    (should (equal (emacsvox-aural--encode-timeline-delivery-fields nil nil)
                   '(:delivery_policy "ordered")))))

(ert-deftest emacsvox-aural-builds-rich-structured-timeline ()
  "Structured plans retain voices, effects, overlays, pauses, and semantics."
  (require 'omnivox-voices)
  (let* ((tts-program "omnivox")
         (omnivox-average-pitch-contrast 0.5)
         (cue
          (emacsvox-aural--make-concrete-action
           :id 'opening :kind 'cue :resource "/tmp/opening.ogg"
           :anchor 'object :source 'scheme :cue 'open-object :balance -0.5))
         (tone
          (emacsvox-aural--make-concrete-action
           :id 'capital :kind 'tone :pitch 880 :duration 35
           :audio-mode 'insert
           :anchor 'transition :source 'capitalization))
         (content
          (emacsvox-aural--make-concrete-content
           :text "Hello" :speak t :voice-request 'heading
           :voice-command "[[logical_voice heading]]"
           :voice-style '(:rate-offset -4 :average-pitch 3 :reverb 4 :echo 2)
           :balance 0.5))
         (plan
          (emacsvox-aural--make-concrete-plan
           :before (list cue) :content content :after (list tone)
           :context '(:icons-enabled t)))
         (built
          (cl-letf
              (((symbol-function 'processp) (lambda (_) t))
               ((symbol-function 'process-get)
                (lambda (_ property)
                  (eq property
                      emacsvox-aural--relative-rate-process-property))))
            (emacsvox-aural--build-structured-timeline
             7 19 (list (list plan "Hello" 20)))))
         (envelope (car built))
         (span (aref (plist-get envelope :spans) 0))
         (actions (append (plist-get envelope :actions) nil))
         (audio
          (seq-find
           (lambda (action) (equal (plist-get action :type) "audio"))
           actions))
         (silence
          (seq-find
           (lambda (action) (equal (plist-get action :type) "silence"))
           actions))
         (wire-tone
          (seq-find
           (lambda (action) (equal (plist-get action :type) "tone"))
           actions)))
    (should (= (plist-get envelope :protocol_version) 3))
    (should (= (plist-get envelope :generation) 7))
    (should (= (plist-get envelope :dispatch_id) 19))
    (should (equal (plist-get envelope :delivery_policy) "ordered"))
    (should-not (plist-member envelope :replacement_key))
    (should (equal (plist-get span :text) "Hello"))
    (should (equal (plist-get span :logical_voice_id) "heading"))
    (should-not (plist-member (plist-get span :acss) :rate))
    (should (= (plist-get span :rate_offset) -4))
    (should
     (= (plist-get (plist-get span :acss) :average_pitch) (/ 4.0 9.0)))
    (should (equal (plist-get (plist-get span :effects) :mode) "replace"))
    (should
     (=
      (plist-get
       (plist-get (plist-get span :effects) :style) :reverb)
      (/ 4.0 9.0)))
    (should
     (=
      (plist-get (plist-get (plist-get span :effects) :style) :pan)
      0.75))
    (should (equal (plist-get audio :mode) "overlay"))
    (should (equal (plist-get audio :effect_bus) "dry"))
    (should (= (plist-get audio :pan) 0.25))
    (should (equal (plist-get audio :path) "/tmp/opening.ogg"))
    (should (= (plist-get silence :duration_ms) 20))
    (should (= (plist-get wire-tone :frequency_hz) 880.0))
    (should (equal (plist-get wire-tone :mode) "insert"))
    (should
     (=
      (length
       (seq-filter
        (lambda (action)
          (equal (plist-get action :type) "semantic_event"))
        actions))
      2))
    (should (= (length (cadr built)) 4))))

(ert-deftest emacsvox-aural-normalizes-effect-neutral-points-exactly ()
  "Portable effect levels preserve every documented neutral point on wire."
  (should
   (equal
    (emacsvox-aural--timeline-style-effects
     '(:gain 5 :low-pass 9 :high-pass 0 :pan 5 :reverb 0 :echo 0 :chorus 0))
    '(:gain 0.5 :low_pass 1.0 :high_pass 0.0
      :pan 0.5 :reverb 0.0 :echo 0.0 :chorus 0.0))))

(ert-deftest emacsvox-aural-timeline-applies-omnivox-pitch-contrast ()
  "Structured Omnivox timelines use the configured average-pitch scaling."
  (cl-letf
      (((symbol-function 'tts--omnivox-program-p) (lambda (&optional _) t))
       ((symbol-function 'omnivox-scale-average-pitch)
        (lambda (value)
          (let ((neutral (/ 5.0 9.0)))
            (+ neutral (* 0.5 (- value neutral)))))))
    (let ((acss (emacsvox-aural--timeline-style-acss
                 '(:average-pitch 6 :stress 4))))
      (should
       (< (abs (- (plist-get acss :average_pitch) (/ 5.5 9.0))) 1e-9))
      (should (= (plist-get acss :stress) (/ 4.0 9.0))))))

(ert-deftest emacsvox-aural-structured-timeline-coalesces-css-face-runs ()
  "Equivalent CSS face boundaries do not split words into synthesis calls."
  (emacsvox-test--with-transport-scheme
    (let* ((face '((:foreground "#212121")))
           (text
            (concat
             (propertize "S" 'face (copy-tree face))
             (propertize "ender" 'face (copy-tree face))))
           (context
            '(:module core
              :mode notmuch-show-mode
              :mode-lineage (notmuch-show-mode special-mode)
              :occasion navigation
              :face-presentation-enabled t
              :voice-lock-enabled nil
              :icons-enabled nil))
           (prepared (emacsvox-aural-prepare-text text nil context))
           (runs (emacsvox-test--concrete-runs-in prepared))
           (envelope
            (car
             (emacsvox-aural--build-structured-timeline 7 11 runs)))
           (spans (plist-get envelope :spans)))
      (should (= (length runs) 2))
      (should (= (length spans) 1))
      (should (equal (plist-get (aref spans 0) :text) "Sender")))))

(ert-deftest emacsvox-aural-structured-timeline-keeps-real-voice-runs ()
  "A genuine structured voice change remains a synthesis boundary."
  (let* ((object '(inferred-object 1))
         (left
          (emacsvox-aural--make-concrete-plan
           :object-id object
           :content
           (emacsvox-aural--make-concrete-content
            :text "S" :speak t :voice-request 'emphasis)
           :context '(:icons-enabled nil)))
         (right
          (emacsvox-aural--make-concrete-plan
           :object-id object
           :content
           (emacsvox-aural--make-concrete-content
            :text "ender" :speak t :voice-request 'default)
           :context '(:icons-enabled nil)))
         (envelope
          (car
           (emacsvox-aural--build-structured-timeline
            7 12 (list (list left "S" nil) (list right "ender" nil)))))
         (spans (plist-get envelope :spans)))
    (should (= (length spans) 2))
    (should
     (equal
      (mapcar (lambda (span) (plist-get span :text)) (append spans nil))
      '("S" "ender")))))

(ert-deftest emacsvox-aural-structured-timeline-preserves-delivery-policy ()
  "Version 3 carries ordered, urgent, and keyed replacement semantics."
  (let ((plan
         (emacsvox-aural--make-concrete-plan
          :content
          (emacsvox-aural--make-concrete-content
           :text "Policy" :speak t)
          :context '(:icons-enabled nil))))
    (dolist
        (case
         '((ordered nil "ordered" nil)
           (urgent nil "urgent" nil)
           (replaceable navigation "replaceable" "navigation")))
      (let* ((emacsvox-aural-submission-delivery-policy (nth 0 case))
             (emacsvox-aural-submission-replacement-key (nth 1 case))
             (envelope
              (car
               (emacsvox-aural--build-structured-timeline
                8 20 (list (list plan "Policy" nil))))))
        (should (= (plist-get envelope :protocol_version) 3))
        (should (equal (plist-get envelope :delivery_policy) (nth 2 case)))
        (if (nth 3 case)
            (should
             (equal (plist-get envelope :replacement_key) (nth 3 case)))
          (should-not (plist-member envelope :replacement_key)))))))

(ert-deftest emacsvox-aural-structured-timeline-bounds-replacement-key ()
  "Replacement identity is rejected before an invalid timeline is written."
  (let* ((emacsvox-aural-submission-delivery-policy 'replaceable)
         (emacsvox-aural-submission-replacement-key (make-string 129 ?x))
         (plan
          (emacsvox-aural--make-concrete-plan
           :content
           (emacsvox-aural--make-concrete-content :text "Bounded" :speak t)
           :context '(:icons-enabled nil))))
    (should-error
     (emacsvox-aural--build-structured-timeline
      1 1 (list (list plan "Bounded" nil)))
     :type 'error)))

(ert-deftest emacsvox-aural-structured-timeline-bounds-total-actions ()
  "V3 accepts 4,096 distributed actions and rejects the next action."
  (let* ((spans
          (vconcat
           (cl-loop
            for span-id from 1 to 9
            collect
            (list
             :id span-id :text "test" :logical_voice_id :null
             :acss nil :effects '(:mode "retain")))))
         (actions
          (vconcat
           (cl-loop
            for index below emacsvox-aural--timeline-max-actions
            for span-id = (1+ (/ index 512))
            collect
            (list
             :id (format "semantic.%d" index)
             :position
             (emacsvox-aural--timeline-position span-id 'after)
             :lifecycle_anchor "run"
             :type "semantic_event"))))
         (envelope
          (list
           :protocol_version 3 :generation 1 :dispatch_id 1
           :delivery_policy "ordered"
           :spans spans :actions actions)))
    (should (= emacsvox-aural--timeline-max-actions 4096))
    (should (eq (emacsvox-aural--validate-structured-timeline envelope) envelope))
    (setq
     envelope
     (plist-put
      envelope :actions
      (vconcat
       actions
       (vector
        (list
         :id "overflow"
         :position (emacsvox-aural--timeline-position 9 'after)
         :lifecycle_anchor "run"
         :type "semantic_event")))))
    (should-error
     (emacsvox-aural--validate-structured-timeline envelope)
     :type 'emacsvox-aural-transport-error)))

(ert-deftest emacsvox-aural-structured-timeline-bounds-source-action-window ()
  "The sender accepts 512 actions in one source window and rejects 513."
  (let* ((actions
          (vconcat
           (cl-loop
            for index below emacsvox-aural--timeline-max-actions-per-speech-window
            collect
            (list
             :id (format "semantic.%d" index)
             :position (emacsvox-aural--timeline-position 1 'after)
             :lifecycle_anchor "run"
             :type "semantic_event"))))
         (envelope
          (list
           :protocol_version 3 :generation 1 :dispatch_id 1
           :delivery_policy "ordered"
           :spans
           [(:id 1 :text "test" :logical_voice_id :null
             :acss nil :effects (:mode "retain"))]
           :actions actions)))
    (should (= emacsvox-aural--timeline-max-actions-per-speech-window 512))
    (should (eq (emacsvox-aural--validate-structured-timeline envelope) envelope))
    (setq
     envelope
     (plist-put
      envelope :actions
      (vconcat
       actions
       (vector
        (list
         :id "overflow"
         :position (emacsvox-aural--timeline-position 1 'after)
         :lifecycle_anchor "run"
         :type "semantic_event")))))
    (should-error
     (emacsvox-aural--validate-structured-timeline envelope)
     :type 'emacsvox-aural-transport-error)))

(ert-deftest emacsvox-aural-structured-timeline-allows-distributed-window-actions ()
  "More than 512 span actions remain valid when separate windows own them."
  (let* ((text
          (mapconcat
           (lambda (index) (format "word%d" index))
           (number-sequence 1 30) " "))
         (second-window (string-match-p "word16" text))
         (actions
          (vconcat
           (cl-loop
            for index below 513
            collect
            (list
             :id (format "semantic.%d" index)
             :position
             (if (< index 256)
                 (emacsvox-aural--timeline-position 1 'before)
               (emacsvox-aural--timeline-text-offset-position
                1 second-window 'before))
             :lifecycle_anchor "run"
             :type "semantic_event"))))
         (envelope
          (list
           :protocol_version 3 :generation 1 :dispatch_id 1
           :delivery_policy "ordered"
           :spans
           (vector
            (list
             :id 1 :text text :logical_voice_id :null
             :acss nil :effects '(:mode "retain")))
           :actions actions)))
    (should
     (equal
      (append
       (emacsvox-aural--timeline-source-word-spans "one[*]two three")
       nil)
      '((0 . 3) (6 . 9) (10 . 15))))
    (should (eq (emacsvox-aural--validate-structured-timeline envelope) envelope))))

(ert-deftest emacsvox-aural-structured-timeline-matches-interop-fixtures ()
  "The documented V1/V2 Base64 vectors match Emacs UTF-8 JSON encoding."
  (dolist
      (case
       '(((:protocol_version 1 :generation 27 :dispatch_id 91
           :spans [(:id 1 :text "café 日本")] :actions [])
          "eyJwcm90b2NvbF92ZXJzaW9uIjoxLCJnZW5lcmF0aW9uIjoyNywiZGlzcGF0Y2hfaWQiOjkxLCJzcGFucyI6W3siaWQiOjEsInRleHQiOiJjYWbDqSDml6XmnKwifV0sImFjdGlvbnMiOltdfQ==")
         ((:protocol_version 2 :generation 27 :dispatch_id 91
           :delivery_policy "replaceable" :replacement_key "speaker"
           :spans [(:id 1 :text "café 日本")] :actions [])
          "eyJwcm90b2NvbF92ZXJzaW9uIjoyLCJnZW5lcmF0aW9uIjoyNywiZGlzcGF0Y2hfaWQiOjkxLCJkZWxpdmVyeV9wb2xpY3kiOiJyZXBsYWNlYWJsZSIsInJlcGxhY2VtZW50X2tleSI6InNwZWFrZXIiLCJzcGFucyI6W3siaWQiOjEsInRleHQiOiJjYWbDqSDml6XmnKwifV0sImFjdGlvbnMiOltdfQ==")))
    (should
     (equal
      (emacsvox-aural--encode-structured-timeline (car case))
      (cadr case)))))

(ert-deftest emacsvox-aural-multipart-framing-preserves-one-unicode-envelope ()
  "V3 fragments serialized bytes without splitting spans or positioned actions."
  (let* ((text (apply #'concat (make-list 30 "café 日本 TestCase ")))
         (tone
          (emacsvox-aural--make-concrete-action
           :id 'capital :kind 'tone :pitch 880 :duration 25
           :audio-mode 'insert :anchor 'transition :source 'capitalization))
         (context '(:icons-enabled nil))
         (positioned
          (list
           (list
            :utf8-offset 6
            :actions
            (list
             (emacsvox-aural--make-concrete-positioned-action
              :action tone :context context)))))
         (plan
          (emacsvox-aural--make-concrete-plan
           :content
           (emacsvox-aural--make-concrete-content
            :text text :speak t :voice-request 'comment)
           :context context))
         (envelope
          (car
           (emacsvox-aural--build-structured-timeline
            17 29 (list (list plan text nil positioned)))))
         (emacsvox-aural--timeline-frame-max-bytes 128)
         (emacsvox-aural--timeline-aggregate-max-bytes 8192)
         (emacsvox-aural--timeline-encoded-fragment-max-bytes
          (* 4 (/ (+ emacsvox-aural--timeline-frame-max-bytes 2) 3)))
         (commands (emacsvox-aural--frame-structured-timeline envelope))
         (decoded (emacsvox-test--decode-multipart-timeline commands))
         (round-tripped (plist-get decoded :envelope))
         (actions (plist-get round-tripped :actions))
         (wire-tone
          (seq-find
           (lambda (action) (equal (plist-get action :type) "tone"))
           actions)))
    (should (> (length commands) 1))
    (should (<= (length commands) emacsvox-aural--timeline-max-parts))
    (should (= (plist-get decoded :version) 3))
    (should (= (plist-get decoded :generation) 17))
    (should (= (plist-get decoded :dispatch-id) 29))
    (should (= (plist-get decoded :part-count) (length commands)))
    (should (= (length (plist-get round-tripped :spans)) 1))
    (should
     (equal
      (plist-get (car (plist-get round-tripped :spans)) :text)
      text))
    (should wire-tone)
    (should
     (equal
      (plist-get (plist-get wire-tone :position) :position)
      "text_offset"))
    (should (= (plist-get (plist-get wire-tone :position) :utf8_offset) 6))))

(ert-deftest emacsvox-aural-timeline-frame-boundary-is-decoded-json-size ()
  "An exact-size V3 payload stays direct and one byte less becomes multipart."
  (let* ((plan
          (emacsvox-aural--make-concrete-plan
           :content
           (emacsvox-aural--make-concrete-content
            :text "boundary café" :speak t)
           :context '(:icons-enabled nil)))
         (envelope
          (car
           (emacsvox-aural--build-structured-timeline
            3 5 (list (list plan "boundary café" nil)))))
         (payload (emacsvox-aural--structured-timeline-payload envelope))
         (payload-bytes (car payload)))
    (let ((emacsvox-aural--timeline-frame-max-bytes payload-bytes))
      (should
       (string-prefix-p
        "emacsvox_timeline {"
        (car (emacsvox-aural--frame-structured-timeline envelope)))))
    (let* ((emacsvox-aural--timeline-frame-max-bytes (1- payload-bytes))
           (emacsvox-aural--timeline-encoded-fragment-max-bytes
            (* 4 (/ (+ emacsvox-aural--timeline-frame-max-bytes 2) 3)))
           (commands (emacsvox-aural--frame-structured-timeline envelope)))
      (should (> (length commands) 1))
      (should
       (cl-every
        (lambda (command)
          (string-prefix-p "emacsvox_timeline_part 3 " command))
        commands)))))

(ert-deftest emacsvox-aural-multipart-framing-rejects-too-many-parts ()
  "A logical presentation cannot exceed the negotiated 64-part bound."
  (let* ((text (make-string 512 ?x))
         (plan
          (emacsvox-aural--make-concrete-plan
           :content
           (emacsvox-aural--make-concrete-content :text text :speak t)
           :context '(:icons-enabled nil)))
         (envelope
          (car
           (emacsvox-aural--build-structured-timeline
            1 1 (list (list plan text nil)))))
         (emacsvox-aural--timeline-frame-max-bytes 32)
         (emacsvox-aural--timeline-aggregate-max-bytes 4096)
         (emacsvox-aural--timeline-encoded-fragment-max-bytes 44)
         (emacsvox-aural--timeline-max-parts 2))
    (should-error
     (emacsvox-aural--frame-structured-timeline envelope)
     :type 'emacsvox-aural-transport-error)))

(ert-deftest emacsvox-aural-requires-negotiated-timeline-v3 ()
  "Older timelines are diagnosed instead of silently lowering Aural policy."
  (let* ((process
          (make-pipe-process
           :name "emacsvox-timeline-version-test" :buffer nil :noquery t))
         (tts-speaker-process process))
    (unwind-protect
        (progn
          (emacsvox-aural-enable-structured-timeline process 1)
          (should-error
           (emacsvox-aural-structured-timeline-available-p)
           :type 'error)
          (emacsvox-aural-enable-structured-timeline process 2)
          (should-error
           (emacsvox-aural-structured-timeline-available-p)
           :type 'error)
          (emacsvox-aural-enable-structured-timeline process 3)
          (should (emacsvox-aural-structured-timeline-available-p)))
      (delete-process process))))

(ert-deftest emacsvox-aural-indexes-dense-unicode-offsets-in-one-pass ()
  "UTF-8 offset indexing accepts boundaries and rejects split characters."
  (let* ((text "aé日𐐷z")
         (encoder (symbol-function 'encode-coding-string))
         (encode-count 0)
         positions)
    (cl-letf
        (((symbol-function 'encode-coding-string)
          (lambda (&rest arguments)
            (cl-incf encode-count)
            (apply encoder arguments))))
      (setq
       positions
       (emacsvox-aural--utf8-offset-position-table
        text '(10 0 3 3 11 1))))
    (should (= encode-count 1))
    (should (= (gethash 0 positions) 0))
    (should (= (gethash 1 positions) 1))
    (should (= (gethash 3 positions) 2))
    (should (= (gethash 10 positions) 4))
    (should (= (gethash 11 positions) 5))
    (should-error
     (emacsvox-aural--utf8-offset-position-table text '(2))
     :type 'emacsvox-aural-transport-error)
    (should-error
     (emacsvox-aural--utf8-offset-position-table text '(12))
     :type 'emacsvox-aural-transport-error)))

(ert-deftest emacsvox-aural-positioned-actions-use-a-running-utf8-offset ()
  "Dense buffer properties retain exact UTF-8 byte boundaries."
  (with-temp-buffer
    (insert "aé日Z")
    (dotimes (index 4)
      (put-text-property
       (+ (point-min) index) (+ (point-min) index 1)
       emacsvox-aural-concrete-positioned-actions-property
       (list (list :index index))))
    (let* ((payload (buffer-substring-no-properties (point-min) (point-max)))
           (byte-counter (symbol-function 'string-bytes))
           (examined-characters 0)
           positioned)
      (cl-letf
          (((symbol-function 'string-bytes)
            (lambda (text)
              (cl-incf examined-characters (length text))
              (funcall byte-counter text))))
        (setq
         positioned
         (tts--concrete-positioned-actions
          (point-min) (point-max) payload)))
      (should (= examined-characters (length payload)))
      (should
       (equal
        (mapcar
         (lambda (entry) (plist-get entry :utf8-offset))
         positioned)
        '(0 1 3 6)))
      (should
       (equal
        (mapcar
         (lambda (entry)
           (plist-get (car (plist-get entry :actions)) :index))
         positioned)
        '(0 1 2 3))))))

(ert-deftest emacsvox-aural-capital-tones-preserve-camel-case-span ()
  "Capital tones use internal offsets without splitting a camel-case word."
  (emacsvox-test--with-transport-scheme
    (let ((tts-caps t)
          (emacsvox-capitalization-presentation 'tone))
      (cl-letf
          (((symbol-function
             'emacsvox-aural-structured-timeline-available-p)
            (lambda () t)))
        (let* ((prepared
                (emacsvox-aural-prepare-text
                 "TestCase" nil (emacsvox-test--transport-context)))
               (plan (emacsvox-aural-concrete-plan-at 0 prepared))
               (positioned
                (with-temp-buffer
                  (insert prepared)
                  (tts--concrete-positioned-actions
                   (point-min) (point-max))))
               (envelope
                (car
                 (emacsvox-aural--build-structured-timeline
                  1 1 (list (list plan "TestCase" nil positioned)))))
               (spans (append (plist-get envelope :spans) nil))
               (tones
                (seq-filter
                 (lambda (action)
                   (equal (plist-get action :type) "tone"))
                 (append (plist-get envelope :actions) nil))))
          (should
           (cl-loop
            for position from 0 below (length prepared)
            always
            (eq plan (emacsvox-aural-concrete-plan-at position prepared))))
          (should-not
           (text-property-not-all
            0 (length prepared) emacsvox-aural-facts-property nil prepared))
          (should (= (length spans) 1))
          (should (equal (plist-get (car spans) :text) "TestCase"))
          (should (= (length tones) 2))
          (should
           (cl-every
            (lambda (tone) (equal (plist-get tone :mode) "insert"))
            tones))
          (should
           (equal
            (mapcar
             (lambda (tone)
               (let ((position (plist-get tone :position)))
                 (list
                  (plist-get position :position)
                  (plist-get position :span_id)
                  (plist-get position :utf8_offset))))
             tones)
            '(("text_offset" 1 0) ("text_offset" 1 4)))))))))

(ert-deftest emacsvox-aural-capital-tones-preserve-legacy-word-tails ()
  "Legacy tone insertion keeps each capital with the rest of its word."
  (emacsvox-test--with-transport-scheme
    (let* ((tts-caps t)
           (tts-speaker-process nil)
           (emacsvox-capitalization-presentation 'tone)
           (prepared
            (emacsvox-aural-prepare-text
             "This Is a TestCase" nil (emacsvox-test--transport-context)))
           events)
      (with-temp-buffer
        (insert prepared)
        (cl-letf
            (((symbol-function 'tts-voice-reset-code)
              (lambda () "RESET"))
             ((symbol-function 'tts--protocol-queue-code) #'ignore)
             ((symbol-function 'tts--protocol-queue-text)
              (lambda (text) (push (list 'text text) events)))
             ((symbol-function 'emacsvox-aural--protocol-presentation-tone)
              (lambda (pitch duration mode &optional gain shape)
                ;; Default tones carry their classic sine shape explicitly.
                (should (equal shape '(:waveform sine)))
                (should (= (or gain 1) 1))
                (push (list 'tone pitch duration mode) events))))
          (tts-audio-format (point-min) (point-max))))
      (should
       (equal
        (nreverse events)
        '((tone 440 20 insert)
          (text "This ")
          (tone 440 20 insert)
          (text "Is a ")
          (tone 440 20 insert)
          (text "Test")
          (tone 440 20 insert)
          (text "Case")))))))

(ert-deftest emacsvox-aural-structured-timeline-prefers-named-voice-request ()
  "Generated ACSS command names do not replace portable routing identity."
  (let* ((content
          (emacsvox-aural--make-concrete-content
           :text "Prompt" :speak t :voice-request 'lighten-extra
           :voice-command "[[logical_voice acss-a6]] [[pitch 1.2]]"
           :voice-style '(:average-pitch 6 :reverb 5)))
         (plan
          (emacsvox-aural--make-concrete-plan
           :content content :context '(:icons-enabled t)))
         (envelope
          (car
           (emacsvox-aural--build-structured-timeline
            1 1 (list (list plan "Prompt" nil)))))
         (span (aref (plist-get envelope :spans) 0)))
    (should
     (equal (plist-get span :logical_voice_id) "lighten-extra"))))

(defmacro emacsvox-test--with-generated-voices (&rest body)
  "Run BODY with real style issuance and isolated Omnivox adapter state."
  (declare (indent 0) (debug t))
  `(progn
     (require 'omnivox-voices)
     (let ((voice-setup--generated-acss-table (make-hash-table :test #'eq))
           (omnivox-voice-table (make-hash-table :test #'eq))
           (omnivox--logical-acss-table (make-hash-table :test #'equal))
           (omnivox--generated-average-pitch-table (make-hash-table :test #'eq))
           (omnivox-average-pitch-contrast 1.0)
           (omnivox-logical-voice-preferences nil)
           (omnivox-logical-voice-languages nil)
           (omnivox-engine-priority-ids nil)
           )
       (cl-letf (((symbol-function 'tts-voice-defined-p) #'omnivox-voice-defined-p)
                 ((symbol-function 'tts-define-voice-from-acss) #'omnivox-define-voice-from-acss)
                 ((symbol-function 'tts-get-voice-command) #'omnivox-get-voice-command)
                 ((symbol-function 'omnivox--schedule-logical-registration) #'ignore)
                 ((symbol-function 'emacsvox-aural-active-voice-capabilities)
                  (lambda () '(:adapter omnivox :dimensions
                               (average-pitch pitch-range stress richness)))))
         ,@body))))

(ert-deftest emacsvox-aural-generated-voice-replaces-base-before-context-adjustment ()
  "Handles replace a base; raw records patch it, including explicit zero."
  (emacsvox-test--with-generated-voices
    (let* ((handle (voice-from-acss (make-acss :average-pitch 0 :stress 6)))
           (content (emacsvox-aural--make-content-style
                     :voice '(:richness 9 :rate-offset 4))))
      (emacsvox-aural--apply-voice content handle 'new-base)
      (emacsvox-aural--apply-voice content '(:pitch-range 3) 'adjustment)
      (let* ((compiled (emacsvox-aural-compile-voice-style
                        (emacsvox-aural-content-style-voice content)))
             (style (emacsvox-aural-compiled-voice-style compiled)))
        (should (= (plist-get style :average-pitch) 0))
        (should (= (plist-get style :pitch-range) 3))
        (should (= (plist-get style :stress) 6))
        (should-not (plist-get style :richness))
        (should-not (plist-get style :rate-offset))
        (should (eq (emacsvox-aural-compiled-voice-preset compiled) handle)))
      (setf (emacsvox-aural-content-style-voice content) '(:richness 9))
      (emacsvox-aural--apply-voice content (make-acss :average-pitch 0) 'patch)
      (should (equal (emacsvox-aural-content-style-voice content)
                     '(:richness 9 :average-pitch 0))))))

(ert-deftest emacsvox-aural-generated-voice-survives-palette-and-cache-changes ()
  "Raw identity survives adapter reset and ignores shared per-name routes."
  (emacsvox-test--with-generated-voices
    (let* ((handle (voice-from-acss (make-acss :average-pitch 0 :stress 6)))
           (id (symbol-name handle))
           (before (omnivox--logical-definition-json id nil t))
           (omnivox-logical-voice-preferences `((,handle . ((exact "wrong" "wrong")))))
           (omnivox-logical-voice-languages `((,handle . "fr")))
           (emacsvox-aural-voice-palette-registry
            (copy-hash-table emacsvox-aural-voice-palette-registry)))
      (emacsvox-aural-register-voice-palette 'generated-child :summary "Child" :entries nil)
      (clrhash omnivox-voice-table)
      (clrhash omnivox--logical-acss-table)
      (clrhash omnivox--generated-average-pitch-table)
      (let ((emacsvox-aural-voice-palette-override 'generated-child))
        (should (member id (omnivox--logical-voice-ids)))
        (should (equal before (omnivox--logical-definition-json id nil t)))
        (should (equal (plist-get before :acss) '(:average_pitch 0.0 :stress 0.6666666666666666)))
        (should (string-match-p "logical_voice acss-a0-s6"
                                (emacsvox-aural-compile-voice handle)))
        (should (omnivox-voice-defined-p handle))
        (should (equal (emacsvox-aural-voice-runtime--definition-style handle)
                       '(:average-pitch 0 :stress 6)))))))

(ert-deftest emacsvox-aural-generated-maths-voice-reaches-both-speech-lanes ()
  "The maths API's genuine symbol reaches native wire with all raw dimensions."
  (require 'emacsvox-maths)
  (emacsvox-test--with-transport-scheme
    (emacsvox-test--with-generated-voices
      (let* ((handle (emacsvox-maths-acss
                      '((average-pitch . 0) (pitch-range . 3) (stress . 6) (richness . 9))))
             (text (propertize "Formula" 'personality handle)))
        (dolist (lane '(main notification))
          (let* ((result (emacsvox-test--capture-native-timeline text :lane lane))
                 (span (car (plist-get (plist-get result :timeline) :spans))))
            (should (eq (emacsvox-aural-submission-lane (plist-get result :submission)) lane))
            (should (equal (plist-get span :logical_voice_id) (symbol-name handle)))
            (should (equal (plist-get span :acss)
                           '(:average_pitch 0.0 :pitch_range 0.3333333333333333
                             :stress 0.6666666666666666 :richness 1.0)))))))))

(ert-deftest emacsvox-aural-generated-sampler-voices-remain-concrete ()
  "The actual sampler emits issued handles with inspectable raw styles."
  (require 'emacsvox-extras)
  (emacsvox-test--with-generated-voices
    (let ((buffer (generate-new-buffer " *generated-sampler-test*")))
      (unwind-protect
          (save-window-excursion
            (cl-letf (((symbol-function 'get-buffer-create) (lambda (&rest _) buffer)))
              (emacsvox-wizards-generate-voice-sampler 9))
            (with-current-buffer buffer
              (should (= (count-lines (point-min) (point-max)) 16))
              (goto-char (point-min))
              (while (not (eobp))
                (let* ((handle (get-text-property (point) 'personality))
                       (compiled (emacsvox-aural-compile-voice-style handle)))
                  (should (voice-setup--generated-acss-p handle))
                  (should (eq (emacsvox-aural-compiled-voice-preset compiled) handle))
                  (should (numberp (plist-get (emacsvox-aural-compiled-voice-style compiled)
                                             :average-pitch))))
                (forward-line 1))))
        (kill-buffer buffer)))))

(ert-deftest emacsvox-aural-unknown-voice-preserves-both-lanes-without-wire-name ()
  "A missing source personality never becomes an unknown server voice ID."
  (emacsvox-test--with-transport-scheme
    (let ((emacsvox-aural--unknown-voice-diagnostics nil))
      (cl-progv '(test-bound-missing-voice) '(voice-bolden)
        (dolist (lane '(main notification))
          (let* ((text (propertize "Keep this content" 'personality 'test-bound-missing-voice))
                 (result (emacsvox-test--capture-native-timeline text :lane lane))
                 (span (car (plist-get (plist-get result :timeline) :spans))))
            (should (equal (plist-get span :text) "Keep this content"))
            (should (eq (plist-get span :logical_voice_id) :null))
            (should-not (plist-get span :acss)))))
      (should (= (length emacsvox-aural--unknown-voice-diagnostics) 1))
      (should (eq (plist-get (car emacsvox-aural--unknown-voice-diagnostics) :requested)
                  'test-bound-missing-voice)))))

(ert-deftest emacsvox-aural-unknown-voice-diagnostics-are-bounded-and-silent ()
  "Repeated failures do not speak warnings or grow diagnostics without bound."
  (let ((emacsvox-aural--unknown-voice-diagnostics nil)
        (voice-setup--generated-acss-table (make-hash-table :test #'eq)))
    (cl-letf (((symbol-function 'message) (lambda (&rest _) (ert-fail "Warning speech")))
              ((symbol-function 'tts-get-voice-command)
               (lambda (_) (ert-fail "Unknown name reached adapter"))))
      (dotimes (_ 30) (emacsvox-aural-compile-voice-style 'acss-not-issued))
      (should (= (length emacsvox-aural--unknown-voice-diagnostics) 1))
      (dotimes (index 30)
        (emacsvox-aural-compile-voice-style (intern (format "missing-test-%d" index))))
      (should (= (length emacsvox-aural--unknown-voice-diagnostics) 20))
      (should (eq (plist-get (car emacsvox-aural--unknown-voice-diagnostics) :requested)
                  'missing-test-29)))))

(ert-deftest emacsvox-aural-unknown-preset-keeps-explicit-context-and-diagnostic ()
  "An unknown base falls back to ordinary speech before a valid adjustment."
  (require 'emacsvox-aural-preview)
  (emacsvox-test--with-generated-voices
    (let* ((emacsvox-aural--unknown-voice-diagnostics nil)
           (compiled (emacsvox-aural-compile-voice-style '(:preset missing-base :pitch-range 3))))
      (should-not (plist-get (emacsvox-aural-compiled-voice-request compiled) :preset))
      (should-not (emacsvox-aural-compiled-voice-preset compiled))
      (should (= (plist-get (emacsvox-aural-compiled-voice-style compiled) :pitch-range) 3))
      (should (eq (plist-get (car (emacsvox-aural-compiled-voice-degradations compiled)) :requested)
                  'missing-base))
      (should-error (emacsvox-aural-preview-compiled-voice-plan compiled "Preview")
                    :type 'user-error))))

(ert-deftest emacsvox-aural-unavailable-terminal-personality-does-not-claim-preview ()
  "An existing name with a missing implementation retains a precise diagnostic."
  (require 'emacsvox-aural-preview)
  (let ((emacsvox-aural-voice-palette-registry
         (copy-hash-table emacsvox-aural-voice-palette-registry))
        (emacsvox-aural--unknown-voice-diagnostics nil))
    (emacsvox-aural-register-voice-palette
     'broken-terminal :summary "Missing implementation"
     :entries '((custom . test-unavailable-personality)))
    (let ((compiled (emacsvox-aural-compile-voice-style
                     '(:preset custom :stress 0) 'broken-terminal)))
      (should-not (plist-get (emacsvox-aural-compiled-voice-request compiled) :preset))
      (should (eq (plist-get (car (emacsvox-aural-compiled-voice-degradations compiled)) :definition)
                  'test-unavailable-personality))
      (should-error (emacsvox-aural-preview-compiled-voice-plan compiled "Preview")
                    :type 'user-error))))

(ert-deftest emacsvox-aural-structured-timeline-honors-disabled-icons ()
  "Structured lowering retains the frozen auditory-icon policy."
  (let* ((cue
          (emacsvox-aural--make-concrete-action
           :id 'opening :kind 'cue :resource "/tmp/opening.ogg"))
         (plan
          (emacsvox-aural--make-concrete-plan
           :before (list cue)
           :content
           (emacsvox-aural--make-concrete-content :text "Quiet" :speak t)
           :context '(:icons-enabled nil)))
         (actions
          (append
           (plist-get
            (car
             (emacsvox-aural--build-structured-timeline
              1 1 (list (list plan "Quiet" nil))))
            :actions)
           nil)))
    (should-not
     (seq-find
      (lambda (action) (equal (plist-get action :type) "audio"))
      actions))
    (should-not actions)))

(ert-deftest emacsvox-aural-structured-timeline-omits-a-nil-logical-voice ()
  "Plain speech does not turn Lisp nil into a logical voice named nil."
  (let* ((content
          (emacsvox-aural--make-concrete-content :text "Plain" :speak t))
         (plan
          (emacsvox-aural--make-concrete-plan
           :content content :context '(:icons-enabled t)))
         (envelope
          (car
           (emacsvox-aural--build-structured-timeline
            1 1 (list (list plan "Plain" nil)))))
         (span (aref (plist-get envelope :spans) 0)))
    (should (eq (plist-get span :logical_voice_id) :null))))

(ert-deftest emacsvox-aural-ordinary-speech-uses-palette-default-on-both-lanes ()
  "Plain spans return to default after a named span, on both speech lanes."
  (emacsvox-test--with-transport-scheme
    (let ((emacsvox-aural-voice-palette-registry
           (copy-hash-table emacsvox-aural-voice-palette-registry))
          (emacsvox-aural-voice-palette-override 'ordinary-default-test))
      (emacsvox-aural-register-voice-palette
       'ordinary-default-test :summary "Ordinary reading voice"
       :entries '((default . (:family nil :average-pitch 3 :pitch-range nil
                             :stress nil :richness nil :rate-offset -2))))
      (dolist (lane '(main notification))
        (let* ((text (concat "Plain " (propertize "emphasis " 'personality 'bolden) "plain"))
               (result (emacsvox-test--capture-native-timeline text :lane lane))
               (spans (plist-get (plist-get result :timeline) :spans)))
          (should (equal (mapcar (lambda (s) (plist-get s :logical_voice_id)) spans)
                         '("default" "bolden" "default")))
          (dolist (span (list (car spans) (car (last spans))))
            (should (= (plist-get span :rate_offset) -2))
            (should (numberp (plist-get (plist-get span :acss) :average_pitch)))))))))

(ert-deftest emacsvox-aural-palette-default-is-the-base-for-contextual-adjustments ()
  "A sparse rule keeps default routing; an explicit preset still replaces it."
  (emacsvox-test--with-transport-scheme
    (setq emacsvox-aural-session-rules
          '((:id default-context :match (:role heading)
             :render (:content (:voice (:pitch-range 2))))))
    (let* ((result (emacsvox-test--capture-native-timeline "Heading" :facts '(:role heading)))
           (span (car (plist-get (plist-get result :timeline) :spans))))
      (should (equal (plist-get span :logical_voice_id) "default"))
      (should (numberp (plist-get (plist-get span :acss) :pitch_range))))))

(ert-deftest emacsvox-aural-speech-labels-use-palette-default ()
  "Unvoiced before/after labels use the ordinary reading voice too."
  (emacsvox-test--with-transport-scheme
    (setq emacsvox-aural-session-rules
          '((:id default-label :match (:role heading)
             :render (:before ((:id label :kind speech :text "Heading"))))))
    (let* ((result (emacsvox-test--capture-native-timeline "Title" :facts '(:role heading)))
           (spans (plist-get (plist-get result :timeline) :spans)))
      (should (= (length spans) 2))
      (should (equal (mapcar (lambda (s) (plist-get s :logical_voice_id)) spans)
                     '("default" "default"))))))

(ert-deftest emacsvox-aural-delivers-negotiated-structured-timelines-once ()
  "Each direct Aural presentation is built once and replaces its legacy packet."
  (let* ((process
          (make-pipe-process
           :name "emacsvox-structured-delivery-test" :buffer nil :noquery t))
         (tts-speaker-process process)
         (tts--tracked-dispatch-sequence 40)
         (tts--tracked-dispatches (make-hash-table :test #'eql))
         (tts--marker-dispatches (make-hash-table :test #'eql))
         (tts--marker-event-function #'ignore)
         (tts--tracked-completion-function #'ignore)
         (emacsvox-aural--delivery-sequence 0)
         (emacsvox-aural-presentation-history nil)
         (plan
          (emacsvox-aural--make-concrete-plan
           :content
           (emacsvox-aural--make-concrete-content
            :text "structured" :speak t :voice-request 'comment
            :voice-command "[[logical_voice comment]]")
           :context '(:occasion navigation)))
         (builder
          (symbol-function 'emacsvox-aural--build-structured-timeline))
         (build-count 0)
         writes identifiers)
    (unwind-protect
        (progn
          (process-put
           process emacsvox-aural--structured-timeline-process-property 3)
          (process-put process tts--tracked-playback-completion-property t)
          (process-put process tts--marker-playback-events-property t)
          (cl-letf
              (((symbol-function 'process-send-string)
                (lambda (owner command)
                  (push (list owner command) writes)))
               ((symbol-function 'emacsvox-aural--build-structured-timeline)
                (lambda (&rest arguments)
                  (cl-incf build-count)
                  (apply builder arguments)))
               ((symbol-function 'tts-voice-reset-code)
                (lambda () "")))
            (dotimes (_ 2)
              (push
               (emacsvox-aural-call-with-delivery-transaction
                process
                (lambda ()
                  (emacsvox-aural-queue-concrete-plan plan "structured")
                  (tts--protocol-dispatch)))
               identifiers)))
          (setq identifiers (nreverse identifiers)
                writes (nreverse writes))
          (should (equal identifiers '(41 42)))
          (should (= build-count 2))
          (should (= (length writes) 2))
          (cl-mapc
           (lambda (identifier generation write)
             (let ((wire (cadr write)))
               (should
                (string-match
                 "\\`emacsvox_timeline {\\([^}]+\\)}\n\\'" wire))
               (let* ((decoded
                       (decode-coding-string
                        (base64-decode-string (match-string 1 wire)) 'utf-8))
                      (envelope
                       (json-parse-string
                        decoded :object-type 'plist :array-type 'list)))
                 (should (= (plist-get envelope :protocol_version) 3))
                 (should
                  (equal (plist-get envelope :delivery_policy) "ordered"))
                 (should-not (plist-member envelope :replacement_key))
                 (should (= (plist-get envelope :generation) generation))
                 (should (= (plist-get envelope :dispatch_id) identifier))
                 (should
                  (equal
                   (plist-get (car (plist-get envelope :spans)) :text)
                   "structured"))))
             (should (gethash identifier tts--tracked-dispatches))
             (should (gethash identifier tts--marker-dispatches)))
           identifiers '(1 2) writes))
      (dolist (identifier identifiers)
        (tts-cancel-tracked-dispatch identifier))
      (delete-process process))))

(ert-deftest emacsvox-aural-delivers-multipart-timeline-as-one-tracked-write ()
  "All V3 parts share one write, dispatch ID, and callback registration."
  (let* ((process
          (make-pipe-process
           :name "emacsvox-multipart-delivery-test" :buffer nil :noquery t))
         (text (apply #'concat (make-list 40 "café 日本 ")))
         (tts-speaker-process process)
         (tts--tracked-dispatch-sequence 70)
         (tts--tracked-dispatches (make-hash-table :test #'eql))
         (tts--marker-dispatches (make-hash-table :test #'eql))
         (tts--marker-event-function #'ignore)
         (tts--tracked-completion-function #'ignore)
         (emacsvox-aural--delivery-sequence 0)
         (emacsvox-aural--timeline-frame-max-bytes 128)
         (emacsvox-aural--timeline-aggregate-max-bytes 8192)
         (emacsvox-aural--timeline-encoded-fragment-max-bytes
          (* 4 (/ (+ emacsvox-aural--timeline-frame-max-bytes 2) 3)))
         (plan
          (emacsvox-aural--make-concrete-plan
           :content
           (emacsvox-aural--make-concrete-content :text text :speak t)
           :context '(:occasion navigation :icons-enabled nil)))
         writes identifier)
    (unwind-protect
        (progn
          (process-put
           process emacsvox-aural--structured-timeline-process-property 3)
          (process-put process tts--tracked-playback-completion-property t)
          (process-put process tts--marker-playback-events-property t)
          (cl-letf
              (((symbol-function 'process-send-string)
                (lambda (owner command)
                  (push (list owner command) writes)))
               ((symbol-function 'tts-voice-reset-code) (lambda () "")))
            (setq
             identifier
             (emacsvox-aural-call-with-delivery-transaction
              process
              (lambda ()
                (emacsvox-aural-queue-concrete-plan plan text)
                (tts--protocol-dispatch)))))
          (should (= identifier 71))
          (should (= (length writes) 1))
          (should (eq (caar writes) process))
          (let* ((decoded
                  (emacsvox-test--decode-multipart-timeline (cadar writes)))
                 (envelope (plist-get decoded :envelope)))
            (should (> (plist-get decoded :part-count) 1))
            (should (= (plist-get decoded :dispatch-id) identifier))
            (should (= (plist-get envelope :dispatch_id) identifier))
            (should
             (equal
              (plist-get (car (plist-get envelope :spans)) :text)
              text)))
          (should (= (hash-table-count tts--tracked-dispatches) 1))
          (should (= (hash-table-count tts--marker-dispatches) 1))
          (should (gethash identifier tts--tracked-dispatches))
          (should (gethash identifier tts--marker-dispatches)))
      (when identifier (tts-cancel-tracked-dispatch identifier))
      (delete-process process))))

(ert-deftest emacsvox-aural-rejects-unsendable-timelines-atomically ()
  "Aggregate overflow and an oversized resource cause no partial side effects."
  (let* ((process
          (make-pipe-process
           :name "emacsvox-atomic-timeline-rejection-test"
           :buffer nil :noquery t))
         (tts-speaker-process process)
         (tts--tracked-dispatch-sequence 80)
         (tts--tracked-dispatches (make-hash-table :test #'eql))
         (tts--marker-dispatches (make-hash-table :test #'eql))
         (tts--marker-event-function #'ignore)
         (tts--tracked-completion-function #'ignore)
         (emacsvox-aural--delivery-sequence 0)
         (emacsvox-aural-presentation-history nil)
         writes)
    (unwind-protect
        (progn
          (process-put
           process emacsvox-aural--structured-timeline-process-property 3)
          (process-put process tts--tracked-playback-completion-property t)
          (process-put process tts--marker-playback-events-property t)
          (cl-labels
              ((attempt
                (transaction-id plan text aggregate-limit)
                (let* ((emacsvox-aural--timeline-frame-max-bytes 128)
                       (emacsvox-aural--timeline-aggregate-max-bytes
                        aggregate-limit)
                       (emacsvox-aural--timeline-encoded-fragment-max-bytes
                        (*
                         4
                         (/ (+ emacsvox-aural--timeline-frame-max-bytes 2)
                            3))))
                  (should-error
                   (emacsvox-aural-call-with-presentation-transaction
                    transaction-id
                    #'emacsvox-aural-call-with-delivery-transaction
                    process
                    (lambda ()
                      (emacsvox-aural-queue-concrete-plan plan text)
                      (tts--protocol-dispatch)))
                   :type 'emacsvox-aural-transport-error)
                  (should-not writes)
                  (should-not emacsvox-aural-presentation-history)
                  (should (zerop (hash-table-count tts--tracked-dispatches)))
                  (should (zerop (hash-table-count tts--marker-dispatches))))))
            (cl-letf
                (((symbol-function 'process-send-string)
                  (lambda (_owner command) (push command writes)))
                 ((symbol-function 'tts-voice-reset-code) (lambda () "")))
              (let* ((transaction-id 91)
                     (text (make-string 1024 ?x))
                     (plan
                      (emacsvox-aural--make-concrete-plan
                       :content
                       (emacsvox-aural--make-concrete-content
                        :text text :speak t)
                       :context
                       (list
                        :icons-enabled nil
                        :presentation-transaction-id transaction-id))))
                (attempt transaction-id plan text 256))
              (let* ((transaction-id 92)
                     (text "atomic resource")
                     (resource (concat "/" (make-string 4097 ?x)))
                     (cue
                      (emacsvox-aural--make-concrete-action
                       :id 'oversized :kind 'cue :cue 'oversized
                       :resource resource :anchor 'object))
                     (plan
                      (emacsvox-aural--make-concrete-plan
                       :before (list cue)
                       :content
                       (emacsvox-aural--make-concrete-content
                        :text text :speak t)
                       :context
                       (list
                        :icons-enabled t
                        :presentation-transaction-id transaction-id))))
                (attempt transaction-id plan text 8192)))))
      (delete-process process))))

(ert-deftest emacsvox-aural-delivers-tracked-replaceable-timeline-immediately ()
  "Tracked work is written before its ID returns and retains replacement policy."
  (let* ((process
          (make-pipe-process
           :name "emacsvox-structured-replacement-test"
           :buffer nil :noquery t))
         (tts-speaker-process process)
         (tts--tracked-dispatch-sequence 50)
         (tts--tracked-dispatches (make-hash-table :test #'eql))
         (tts--marker-dispatches (make-hash-table :test #'eql))
         (tts--marker-event-function #'ignore)
         (tts--tracked-completion-function #'ignore)
         (emacsvox-aural--pending-deliveries
          (make-hash-table :test #'equal))
         (emacsvox-aural--delivery-sequence 0)
         (plan
          (emacsvox-aural--make-concrete-plan
           :content
           (emacsvox-aural--make-concrete-content
            :text "latest navigation" :speak t)
           :context '(:occasion navigation)))
         writes identifier)
    (unwind-protect
        (progn
          (process-put
           process emacsvox-aural--structured-timeline-process-property 3)
          (process-put process tts--tracked-playback-completion-property t)
          (process-put process tts--marker-playback-events-property t)
          (cl-letf
              (((symbol-function 'process-send-string)
                (lambda (_owner command) (push command writes)))
               ((symbol-function 'tts-voice-reset-code) (lambda () "")))
            (let ((emacsvox-aural-submission-delivery-policy 'replaceable)
                  (emacsvox-aural-submission-replacement-key 'navigation))
              (setq
               identifier
               (emacsvox-aural-call-with-delivery-transaction
                process
                (lambda ()
                  (emacsvox-aural-queue-concrete-plan
                   plan "latest navigation")
                  (tts--protocol-dispatch)))))
            (should
             (= (hash-table-count emacsvox-aural--pending-deliveries) 0)))
          (should (= (length writes) 1))
          (should
           (string-match
            "\\`emacsvox_timeline {\\([^}]+\\)}\n\\'" (car writes)))
          (let* ((decoded
                  (decode-coding-string
                   (base64-decode-string (match-string 1 (car writes)))
                   'utf-8))
                 (envelope
                  (json-parse-string
                   decoded :object-type 'plist :array-type 'list)))
            (should (= (plist-get envelope :protocol_version) 3))
            (should
             (equal (plist-get envelope :delivery_policy) "replaceable"))
            (should
             (equal (plist-get envelope :replacement_key) "navigation"))
            (should (= (plist-get envelope :dispatch_id) identifier)))
          (should (gethash identifier tts--tracked-dispatches))
          (should (gethash identifier tts--marker-dispatches)))
      (when identifier (tts-cancel-tracked-dispatch identifier))
      (delete-process process))))

(ert-deftest emacsvox-aural-delivers-native-replaceable-timeline-immediately ()
  "Untracked navigation bypasses Emacs timers when Omnivox can replace it."
  (let* ((process
          (make-pipe-process
           :name "emacsvox-native-replacement-test"
           :buffer nil :noquery t))
         (tts-speaker-process process)
         (tts--marker-event-function nil)
         (tts--tracked-completion-function nil)
         (emacsvox-aural--pending-deliveries
          (make-hash-table :test #'equal))
         (emacsvox-aural--delivery-sequence 0)
         (plan
          (emacsvox-aural--make-concrete-plan
           :content
           (emacsvox-aural--make-concrete-content
            :text "responsive navigation" :speak t)
           :context '(:occasion navigation)))
         writes)
    (unwind-protect
        (progn
          (process-put
           process emacsvox-aural--structured-timeline-process-property 3)
          (process-put process tts--tracked-playback-completion-property t)
          (cl-letf
              (((symbol-function 'process-send-string)
                (lambda (_owner command) (push command writes)))
               ((symbol-function 'run-with-idle-timer)
                (lambda (&rest _arguments)
                  (ert-fail "Native replacement must not use an Emacs timer")))
               ((symbol-function 'tts--interrupt-process)
                (lambda (&rest _arguments)
                  (ert-fail "Native replacement must not send a hard stop")))
               ((symbol-function 'tts-voice-reset-code) (lambda () "")))
            (let ((emacsvox-aural-submission-delivery-policy 'replaceable)
                  (emacsvox-aural-submission-replacement-key 'navigation)
                  (emacsvox-aural-submission-controls-interruption t))
              (emacsvox-aural-call-with-delivery-transaction
               process
               (lambda ()
                 (emacsvox-aural-queue-concrete-plan
                  plan "responsive navigation")
                 (tts--protocol-dispatch)))))
          (should
           (= (hash-table-count emacsvox-aural--pending-deliveries) 0))
          (should (= (length writes) 1))
          (should
           (string-match
            "\\`emacsvox_timeline {\\([^}]+\\)}\n\\'" (car writes)))
          (let* ((decoded
                  (decode-coding-string
                   (base64-decode-string (match-string 1 (car writes)))
                   'utf-8))
                 (envelope
                  (json-parse-string
                   decoded :object-type 'plist :array-type 'list)))
            (should
             (equal (plist-get envelope :delivery_policy) "replaceable"))
            (should
             (equal (plist-get envelope :replacement_key) "navigation"))))
      (tts--cancel-process-tracked-dispatches process 'cancelled)
      (delete-process process))))

(ert-deftest emacsvox-aural-navigation-hard-stops-only-its-main-lane ()
  "Navigation stops stale main speech without stopping notification speech."
  (let* ((process
          (make-pipe-process
           :name "emacsvox-main-lane-interruption-test"
           :buffer nil :noquery t))
         (tts-speaker-process process)
         (emacsvox-aural--pending-deliveries
          (make-hash-table :test #'equal))
         (emacsvox-aural--delivery-sequence 0)
         (plan
          (emacsvox-aural--make-concrete-plan
           :content
           (emacsvox-aural--make-concrete-content
            :text "next row" :speak t)
           :context '(:occasion navigation)))
         interruptions
         writes)
    (unwind-protect
        (progn
          (process-put
           process emacsvox-aural--structured-timeline-process-property 3)
          (process-put process tts--tracked-playback-completion-property t)
          (cl-letf
              (((symbol-function 'process-send-string)
                (lambda (_owner command) (push command writes)))
               ((symbol-function 'tts--interrupt-process)
                (lambda (owner &optional notifications _preserved)
                  (push (list owner notifications) interruptions)))
               ((symbol-function 'tts-voice-reset-code) (lambda () "")))
            (let ((emacsvox-aural-submission-delivery-policy 'replaceable)
                  (emacsvox-aural-submission-replacement-key 'navigation)
                  (emacsvox-aural-submission-interruption-policy 'lane)
                  (emacsvox-aural-submission-controls-interruption t))
              (emacsvox-aural-call-with-delivery-transaction
               process
               (lambda ()
                 (emacsvox-aural-queue-concrete-plan plan "next row")
                 (tts--protocol-dispatch)))))
          (should (equal interruptions (list (list process nil))))
          (should (= (length writes) 1))
          (should
           (string-match-p "\\`emacsvox_timeline " (car writes))))
      (tts--cancel-process-tracked-dispatches process 'cancelled)
      (delete-process process))))

(ert-deftest emacsvox-aural-notification-submission-is-atomic-and-lane-owned ()
  "A notification cue and text share one submission on the notifier owner."
  (emacsvox-test--with-transport-scheme
    (let ((tts-speaker-process 'main)
          (tts-notify-process 'notification)
          (context
           '(:module notmuch
             :mode notmuch-search-mode
             :mode-lineage (notmuch-search-mode special-mode)
             :occasion notification
             :face-presentation-enabled t
             :voice-lock-enabled nil
             :icons-enabled t))
          logs
          owners
          submission)
      (cl-letf
          (((symbol-function 'process-live-p)
            (lambda (process) (memq process '(main notification))))
           ((symbol-function 'tts-notify-process)
            (lambda () tts-notify-process))
           ((symbol-function 'emacsvox-log-notification)
            (lambda (text) (push text logs)))
           ((symbol-function 'tts-speak)
            (lambda (_text) (push tts-speaker-process owners))))
        (setq
         submission
         (emacsvox-aural-submit-notification
          "Search refreshed, 2 threads"
          :facts '(:role mail-view :events (refresh-completed))
          :context context
          :compatibility-actions
          (list (emacsvox-aural-compatibility-icon 'task-done)))))
      (should (equal owners '(notification)))
      (should (equal logs '("Search refreshed, 2 threads")))
      (should (eq (emacsvox-aural-submission-lane submission) 'notification))
      (should
       (eq
        (emacsvox-aural-submission-interruption-policy submission)
        'none))
      (should
       (equal
        (mapcar
         #'emacsvox-aural-compatibility-action-value
         (emacsvox-aural-submission-compatibility-actions submission))
        '(task-done))))))

(ert-deftest emacsvox-aural-failed-tracked-transaction-does-not-issue-id ()
  "A failed outer write neither returns an ID nor commits callback ownership."
  (let* ((process
          (make-pipe-process
           :name "emacsvox-tracked-transaction-failure-test"
           :buffer nil :noquery t))
         (tts-speaker-process process)
         (tts-program "/tmp/emacsvox/servers/omnivox")
         (tts--tracked-dispatch-sequence 60)
         (tts--tracked-dispatches (make-hash-table :test #'eql))
         (tts--marker-dispatches (make-hash-table :test #'eql))
         (tts--tracked-completion-function #'ignore)
         (emacsvox-aural--delivery-sequence 0)
         (emacsvox-aural-last-delivery-failure nil)
         result)
    (unwind-protect
        (progn
          (process-put process tts--tracked-playback-completion-property t)
          (cl-letf
              (((symbol-function 'process-send-string)
                (lambda (&rest _arguments)
                  (error "simulated transaction write failure")))
               ((symbol-function 'message) #'ignore))
            (setq
             result
             (emacsvox-aural-call-with-delivery-transaction
              process
              (lambda ()
                (emacsvox-aural-delivery-send process "q {tracked }\n")
                (tts--protocol-dispatch-tracked #'ignore)))))
          (should-not result)
          (should (= (hash-table-count tts--tracked-dispatches) 0))
          (should (= (hash-table-count tts--marker-dispatches) 0))
          (should
           (eq
            (plist-get emacsvox-aural-last-delivery-failure :reason)
            'process-send-error)))
      (delete-process process))))

(ert-deftest emacsvox-aural-capitalization-sync-keeps-structured-timeline ()
  "Capitalization state sync cannot force positioned tones onto legacy wire."
  (dolist (mode '("some" some (profile "prose" some)))
  (emacsvox-test--with-transport-scheme
    (let* ((text
            "The quick brown donkey fell off the ledge because he hit the edge of the sledge with his WEDGE")
           (wedge-offset
            (string-bytes (substring text 0 (string-match "WEDGE" text))))
           (process
            (make-pipe-process
             :name "emacsvox-capitalization-timeline-test"
             :buffer nil :noquery t))
           (tts-speaker-process process)
           (tts-notify-process nil)
           (tts-caps t)
           (tts-split-caps t)
           (tts-stop-immediately nil)
           (tts-punctuation-mode mode)
           (tts-speech-rate 100)
           (tts-quiet nil)
           (voice-lock-mode t)
           (emacsvox-capitalization-presentation 'tone)
           (emacsvox-aural-submission-context
            '(:mode text-mode :mode-lineage (text-mode)
              :occasion continuous :face-presentation-enabled t
              :voice-lock-enabled t :icons-enabled nil))
           (emacsvox-aural-submission-occasion 'continuous)
           (emacsvox-aural--delivery-sequence 0)
           writes)
      (unwind-protect
          (progn
            (process-put process 'omnivox-punctuation-profiles
                         (list (list :id "prose" :fallback "some" :sha256 (make-string 64 ?a))))
            (process-put
             process emacsvox-aural--structured-timeline-process-property 3)
            (process-put process tts--tracked-playback-completion-property t)
            (process-put
             process emacsvox-aural--presentation-tone-process-property 1)
            (process-put
             process tts--capitalization-presentation-property t)
            (cl-letf
                (((symbol-function 'process-send-string)
                  (lambda (_owner command) (push command writes)))
                 ((symbol-function 'tts-voice-reset-code)
                  (lambda () "")))
              (tts-speak text))
            (should (= (length writes) 1))
            (let ((wire (car writes)))
              (when (listp mode)
                (should (string-match-p "tts_set_punctuation_profile prose" wire)))
              (should
               (string-prefix-p
                "tts_set_capitalization_presentation tone\n"
                wire))
              (should-not (string-match-p "\nt [0-9]" wire))
              (should
               (string-match
                "emacsvox_timeline {\\([^}]+\\)}\n\\'" wire))
              (let* ((decoded
                      (decode-coding-string
                       (base64-decode-string (match-string 1 wire)) 'utf-8))
                     (envelope
                      (json-parse-string
                       decoded :object-type 'plist :array-type 'list))
                     (tones
                      (seq-filter
                       (lambda (action)
                         (equal (plist-get action :type) "tone"))
                       (plist-get envelope :actions))))
                (should (= (length tones) 2))
                (should
                 (equal
                  (mapcar
                   (lambda (tone)
                     (let ((position (plist-get tone :position)))
                       (list
                        (plist-get tone :frequency_hz)
                        (plist-get position :utf8_offset))))
                   tones)
                  (list (list 440.0 0) (list 1300.0 wedge-offset)))))))
        (tts--cancel-process-tracked-dispatches process 'cancelled)
        (delete-process process))))))

(ert-deftest emacsvox-aural-keeps-whole-legacy-packet-on-raw-write ()
  "An unmodelled command prevents partial structured conversion."
  (let* ((process
          (make-pipe-process
           :name "emacsvox-structured-fallback-test" :buffer nil :noquery t))
         (tts-speaker-process process)
         (emacsvox-aural--delivery-sequence 0)
         (plan
          (emacsvox-aural--make-concrete-plan
           :content
           (emacsvox-aural--make-concrete-content
            :text "legacy" :speak t)))
         writes)
    (unwind-protect
        (progn
          (process-put
           process emacsvox-aural--structured-timeline-process-property 3)
          (cl-letf
              (((symbol-function 'process-send-string)
                (lambda (_owner command) (push command writes)))
               ((symbol-function 'tts-voice-reset-code)
                (lambda () "")))
            (emacsvox-aural-call-with-delivery-transaction
             process
             (lambda ()
               (emacsvox-aural-delivery-send process "unmodelled\n")
               (emacsvox-aural-queue-concrete-plan plan "legacy")
               (tts--protocol-dispatch))))
          (let ((wire (apply #'concat (nreverse writes))))
            (should (string-prefix-p "unmodelled\n" wire))
            (should (string-match-p "q {legacy }" wire))
            (should (string-suffix-p "d\n" wire))
            (should-not (string-match-p "emacsvox_timeline" wire))))
      (delete-process process))))

(ert-deftest emacsvox-aural-legacy-tone-does-not-drop-surrounding-speech ()
  "A legacy speaker receives its ordered tone and the complete speech packet."
  (let* ((process
          (make-pipe-process
           :name "emacsvox-legacy-tone-fallback-test"
           :buffer nil :noquery t))
         (tts-speaker-process process)
         (emacsvox-aural--delivery-sequence 0)
         (plan
          (emacsvox-aural--make-concrete-plan
           :before
           (list
            (emacsvox-aural--make-concrete-action
             :kind 'tone :pitch 130.8 :duration 150
             :audio-mode 'overlay))
           :content
           (emacsvox-aural--make-concrete-content
            :text "legacy" :speak t)))
         writes)
    (unwind-protect
        (cl-letf
            (((symbol-function 'process-send-string)
              (lambda (_owner command) (push command writes)))
             ((symbol-function 'tts-voice-reset-code)
              (lambda () "")))
          (emacsvox-aural-call-with-delivery-transaction
           process
           (lambda ()
             (emacsvox-aural-queue-concrete-plan plan "legacy")
             (tts--protocol-dispatch)))
          (let ((wire (apply #'concat (nreverse writes))))
            (should (string-prefix-p "t 131 150\n" wire))
            (should (string-match-p "q {legacy }" wire))
            (should (string-suffix-p "d\n" wire))
            (should-not (string-match-p "emacsvox_tone" wire))))
      (delete-process process))))

(ert-deftest emacsvox-aural-delivery-keeps-stops-immediate-and-cancellable ()
  "Stops bypass collection and prevent pending speech from returning later."
  (let ((emacsvox-aural--pending-deliveries
         (make-hash-table :test #'equal))
        (emacsvox-aural--delivery-sequence 0)
        writes)
    (cl-letf
        (((symbol-function 'process-send-string)
          (lambda (process command)
            (push (list process command) writes)))
         ((symbol-function 'process-live-p)
          (lambda (process) (eq process 'speech)))
         ((symbol-function 'run-with-idle-timer)
          (lambda (&rest _arguments) 'timer))
         ((symbol-function 'cancel-timer) #'ignore))
      (let ((tts-speaker-process 'speech)
            (emacsvox-aural-submission-delivery-policy 'replaceable)
            (emacsvox-aural-submission-replacement-key 'speaker))
        (emacsvox-aural-call-with-delivery-transaction
         'speech
         (lambda ()
           (tts--protocol-stop)
           (tts--protocol-queue-text "obsolete")
           (tts--protocol-dispatch)))
        (should (equal writes '((speech "s\n"))))
        (should (= (hash-table-count emacsvox-aural--pending-deliveries) 1))
        (tts-stop)
        (should
         (= (hash-table-count emacsvox-aural--pending-deliveries) 0))
        (emacsvox-aural-flush-pending-deliveries 'speech)
        (should
         (equal
          (nreverse writes)
          '((speech "s\n") (speech "s\n"))))))))

(ert-deftest emacsvox-aural-delivery-records-dead-process-failure ()
  "Delivery to a retired process leaves actionable diagnostics."
  (let ((process
         (make-pipe-process
          :name "emacsvox-dead-delivery-test" :buffer nil :noquery t))
        (emacsvox-aural-last-delivery-failure nil)
        observed)
    (delete-process process)
    (let ((emacsvox-aural-delivery-failed-hook
           (list (lambda (failure) (setq observed failure)))))
      (emacsvox-aural--send-delivery-entries
       (list
        (emacsvox-aural--make-delivery-entry
         :process process :command "q {lost }\nd\n"))
       process 23))
    (should (eq observed emacsvox-aural-last-delivery-failure))
    (should (eq (plist-get observed :reason) 'process-not-live))
    (should (= (plist-get observed :generation) 23))
    (should
     (equal
      (plist-get observed :process-name)
      "emacsvox-dead-delivery-test"))))

(ert-deftest emacsvox-aural-delivery-contains-process-send-failure ()
  "A write race fails one transaction once without committing its effects."
  (let ((first
         (make-pipe-process
          :name "emacsvox-send-failure-owner" :buffer nil :noquery t))
        (emacsvox-aural-last-delivery-failure nil)
        (emacsvox-aural-submission-delivery-policy 'replaceable)
        (emacsvox-aural-submission-replacement-key 'navigation)
        (emacsvox-aural-submission-controls-interruption nil)
        (emacsvox-aural--pending-deliveries
         (make-hash-table :test #'equal))
        (emacsvox-aural--delivery-sequence 0)
        failures
        writes
        effect-committed)
    (unwind-protect
        (progn
          (process-put first 'tts--speech-process-generation 12)
          (let ((emacsvox-aural-delivery-failed-hook
                 (list (lambda (failure) (push failure failures)))))
            (cl-letf
                (((symbol-function 'run-with-idle-timer)
                  (lambda (&rest _arguments) 'timer))
                 ((symbol-function 'cancel-timer) #'ignore))
              (let ((emacsvox-aural--history-transaction-id 81))
                (emacsvox-aural-call-with-delivery-transaction
                 first
                 (lambda ()
                   (emacsvox-aural-delivery-send first "first")
                   (emacsvox-aural-delivery-send first "second")
                   (emacsvox-aural--defer-delivery-effect
                    (lambda () (setq effect-committed t))))))
              (should
               (= (hash-table-count emacsvox-aural--pending-deliveries) 1))
              (cl-letf
                  (((symbol-function 'process-send-string)
                    (lambda (process _command)
                      (push process writes)
                      (error "simulated write failure"))))
                ;; The source transaction's dynamic bindings are gone here.
                (emacsvox-aural-flush-pending-deliveries first))))
          (should (equal writes (list first)))
          (should-not
           (> (hash-table-count emacsvox-aural--pending-deliveries) 0))
          (should-not effect-committed)
          (should (= (length failures) 1))
          (should
           (eq
            (car failures)
            emacsvox-aural-last-delivery-failure))
          (should
           (eq
            (plist-get emacsvox-aural-last-delivery-failure :reason)
            'process-send-error))
          (should
           (eq
            (plist-get emacsvox-aural-last-delivery-failure :condition)
            'error))
          (should
           (=
            (plist-get
             emacsvox-aural-last-delivery-failure :process-generation)
            12))
          (should
           (=
            (plist-get
             emacsvox-aural-last-delivery-failure :transaction-id)
            81))
          (should
           (=
            (plist-get emacsvox-aural-last-delivery-failure :generation)
            1)))
      (delete-process first))))

(ert-deftest emacsvox-aural-delivery-rejects-mixed-process-transaction ()
  "One logical transaction cannot partially write to several processes."
  (let ((emacsvox-aural-submission-delivery-policy 'ordered)
        writes
        effect-committed)
    (cl-letf
        (((symbol-function 'process-send-string)
          (lambda (process command)
            (push (list process command) writes))))
      (should-error
       (emacsvox-aural-call-with-delivery-transaction
        'speech
        (lambda ()
          (emacsvox-aural-delivery-send 'speech "first")
          (emacsvox-aural-delivery-send 'notification "second")
          (emacsvox-aural--defer-delivery-effect
           (lambda () (setq effect-committed t)))))
       :type 'error))
    (should-not writes)
    (should-not effect-committed)))

(ert-deftest emacsvox-aural-history-rejects-failed-immediate-delivery ()
  "Ordered and urgent history is retained only after a successful write."
  (dolist (policy '(ordered urgent))
    (let* ((process
            (make-pipe-process
             :name (format "emacsvox-dead-%s-history-test" policy)
             :buffer nil :noquery t))
           (transaction-id 77)
           (emacsvox-aural-presentation-history nil)
           (emacsvox-aural--presentation-sequence 0)
           (emacsvox-aural-submission-delivery-policy policy)
           (emacsvox-aural-last-delivery-failure nil)
           (plan
            (emacsvox-aural--make-concrete-plan
             :content
             (emacsvox-aural--make-concrete-content
              :text "lost" :speak t)
             :context
             (list :presentation-transaction-id transaction-id))))
      (delete-process process)
      (cl-letf (((symbol-function 'message) #'ignore))
        (emacsvox-aural-call-with-presentation-transaction
         transaction-id
         #'emacsvox-aural-call-with-delivery-transaction
         process
         (lambda ()
           (emacsvox-aural-record-presentation plan)
           (emacsvox-aural-delivery-send
            process "q {lost }\nd\n"))))
      (should-not emacsvox-aural-presentation-history)
      (should
       (eq
        (plist-get emacsvox-aural-last-delivery-failure :reason)
        'process-not-live)))))

(ert-deftest emacsvox-aural-history-retains-successful-immediate-delivery ()
  "Ordered and urgent history commits after the corresponding packet write."
  (dolist (policy '(ordered urgent))
    (let* ((transaction-id 78)
           (emacsvox-aural-presentation-history nil)
           (emacsvox-aural--presentation-sequence 0)
           (emacsvox-aural-submission-delivery-policy policy)
           (plan
            (emacsvox-aural--make-concrete-plan
             :content
             (emacsvox-aural--make-concrete-content
              :text "sent" :speak t)
             :context
             (list :presentation-transaction-id transaction-id)))
           writes)
      (cl-letf
          (((symbol-function 'process-send-string)
            (lambda (process command)
              (push (list process command) writes))))
        (emacsvox-aural-call-with-presentation-transaction
         transaction-id
         #'emacsvox-aural-call-with-delivery-transaction
         'speaker
         (lambda ()
           (emacsvox-aural-record-presentation plan)
           (emacsvox-aural-delivery-send
            'speaker "q {sent }\nd\n"))))
      (should (equal writes '((speaker "q {sent }\nd\n"))))
      (should (= (length emacsvox-aural-presentation-history) 1))
      (should
       (=
        (emacsvox-aural-presentation-record-effective-transaction-id
         (car emacsvox-aural-presentation-history))
        transaction-id)))))

(ert-deftest emacsvox-aural-delivery-orders-pending-before-fifo-output ()
  "Ordered output flushes older replaceable work before its own packet."
  (let ((emacsvox-aural--pending-deliveries
         (make-hash-table :test #'equal))
        (emacsvox-aural--delivery-sequence 0)
        writes)
    (cl-letf
        (((symbol-function 'process-send-string)
          (lambda (process command)
            (push (list process command) writes)))
         ((symbol-function 'run-with-idle-timer)
          (lambda (&rest _arguments) 'timer))
         ((symbol-function 'cancel-timer) #'ignore))
      (let ((emacsvox-aural-submission-delivery-policy 'replaceable)
            (emacsvox-aural-submission-replacement-key 'speaker)
            (tts-speaker-process 'speech))
        (emacsvox-aural-call-with-delivery-transaction
         'speech
         (lambda ()
           (tts--protocol-queue-text "navigation")
           (tts--protocol-dispatch))))
      (let ((emacsvox-aural-submission-delivery-policy 'ordered)
            (tts-speaker-process 'speech))
        (emacsvox-aural-call-with-delivery-transaction
         'speech
         (lambda ()
           (tts--protocol-queue-text "state change")
           (tts--protocol-dispatch))))
      (should
       (equal
        (nreverse writes)
        '((speech "q {navigation }\nd\n")
          (speech "q {state change }\nd\n")))))))

(ert-deftest emacsvox-aural-native-ordered-delivery-does-not-stop-speech ()
  "Native ordered speech queues without legacy stop-before-speaking policy."
  (emacsvox-test--with-transport-scheme
    (let ((emacsvox-aural--pending-deliveries
           (make-hash-table :test #'equal))
          (emacsvox-aural--submission-sequence 0)
          (tts-speaker-process 'speech)
          (tts-notify-process nil)
          (tts-stop-immediately t)
          (tts-stopped-hook nil)
          (tts-quiet nil)
          (voice-lock-mode nil)
          (emacsvox-use-icons nil)
          (emacsvox-pronounce-table nil)
          (emacsvox-pronounce-personality nil)
          (context
           '(:module test
             :mode text-mode
             :mode-lineage (text-mode)
             :occasion state-change
             :face-presentation-enabled t
             :voice-lock-enabled nil
             :icons-enabled nil))
          writes)
      (cl-letf
          (((symbol-function 'process-live-p)
            (lambda (process) (eq process 'speech)))
           ((symbol-function 'process-send-string)
            (lambda (process command)
              (push (list process command) writes)))
           ((symbol-function 'tts-voice-reset-code)
            (lambda () "RESET")))
        (emacsvox-aural-submit
         "ordered native" :context context :delivery-policy 'ordered)
        (should-not (member '(speech "s\n") writes))
        (should
         (string-match-p
          "ordered native" (mapconcat #'cadr (nreverse writes) "")))
        (setq writes nil)
        (let ((emacsvox-aural-submission-context context))
          (tts-speak "legacy speech"))
        (should (= (cl-count "s\n" writes :key #'cadr :test #'equal) 1))))))

(ert-deftest emacsvox-aural-native-urgent-content-interrupts-first ()
  "Urgent native content stops playback before sending its complete packet."
  (emacsvox-test--with-transport-scheme
    (let ((emacsvox-aural--pending-deliveries
           (make-hash-table :test #'equal))
          (emacsvox-aural--submission-sequence 0)
          (tts-speaker-process 'speech)
          (tts-notify-process nil)
          (tts--tracked-dispatches (make-hash-table :test #'eql))
          (tts--marker-dispatches (make-hash-table :test #'eql))
          (tts-stop-immediately nil)
          (tts-stopped-hook nil)
          (tts-quiet nil)
          (voice-lock-mode nil)
          (emacsvox-use-icons nil)
          (emacsvox-pronounce-table nil)
          (emacsvox-pronounce-personality nil)
          cancelled-timer
          terminal-events
          (context
           '(:module test
             :mode text-mode
             :mode-lineage (text-mode)
             :occasion notification
             :face-presentation-enabled t
             :voice-lock-enabled nil
             :icons-enabled nil))
          writes)
      (cl-letf
          (((symbol-function 'process-live-p)
            (lambda (process) (eq process 'speech)))
           ((symbol-function 'process-send-string)
            (lambda (process command)
              (push (list process command) writes)))
           ((symbol-function 'run-with-idle-timer)
            (lambda (&rest _arguments) 'pending-navigation-timer))
           ((symbol-function 'cancel-timer)
            (lambda (timer) (setq cancelled-timer timer)))
           ((symbol-function 'tts-voice-reset-code)
            (lambda () "RESET")))
        (emacsvox-aural-submit
         "pending navigation"
         :context context
         :delivery-policy 'replaceable)
        (should (= (hash-table-count emacsvox-aural--pending-deliveries) 1))
        (puthash
         77
         (cons
          'speech
          (lambda (identifier status)
            (push (list identifier status) terminal-events)))
         tts--tracked-dispatches)
        (setq writes nil)
        (emacsvox-aural-submit
         "urgent content" :context context :delivery-policy 'urgent))
      (should (= (hash-table-count emacsvox-aural--pending-deliveries) 0))
      (should (eq cancelled-timer 'pending-navigation-timer))
      (should (equal terminal-events '((77 cancelled))))
      (should-not (gethash 77 tts--tracked-dispatches))
      (setq writes (nreverse writes))
      (should (equal (cadar writes) "s\n"))
      (should
       (string-match-p
        "urgent content" (mapconcat #'cadr (cdr writes) ""))))))

(ert-deftest emacsvox-aural-native-urgent-actions-interrupt-first ()
  "Urgent action-only output has the same interruption contract as content."
  (emacsvox-test--with-transport-scheme
    (emacsvox-test--transport-scheme
     '((:id urgent-tone
        :match (:role heading :state folded)
        :render
        (:before ((:id alert :kind tone :tone line-empty))))))
    (let ((emacsvox-aural--pending-deliveries
           (make-hash-table :test #'equal))
          (emacsvox-aural--submission-sequence 0)
          (tts-speaker-process 'speech)
          (tts-notify-process nil)
          (tts-stopped-hook nil)
          writes)
      (cl-letf
          (((symbol-function 'processp)
            (lambda (process) (eq process 'speech)))
           ((symbol-function 'process-name) (lambda (_process) "speech"))
         ((symbol-function 'process-live-p)
            (lambda (process) (eq process 'speech)))
           ((symbol-function 'process-get)
            (lambda (_process property)
              (and
               (eq property emacsvox-aural--presentation-tone-process-property)
               1)))
           ((symbol-function 'process-put) #'ignore)
           ((symbol-function 'process-type) (lambda (_) 'pipe))
           ((symbol-function 'process-send-string)
            (lambda (process command)
              (push (list process command) writes))))
        (emacsvox-aural-submit-actions
         :facts '(:role heading :state folded)
         :context
         '(:module test
           :mode text-mode
           :mode-lineage (text-mode)
           :occasion notification
           :icons-enabled nil)
         :delivery-policy 'urgent))
      (should
       (equal
        (nreverse writes)
        '((speech "s\n")
          (speech "emacsvox_tone 1 overlay 130.8 150\nd\n")))))))

(ert-deftest emacsvox-aural-delivery-coalesces-native-navigation-burst ()
  "Real native submissions retain only the final speech protocol packet."
  (emacsvox-test--with-transport-scheme
    (let ((emacsvox-aural--pending-deliveries
           (make-hash-table :test #'equal))
          (emacsvox-aural--delivery-sequence 0)
          (emacsvox-aural--submission-sequence 0)
          (tts-speaker-process 'speech)
          (tts-notify-process nil)
          (tts-stop-immediately t)
          (tts-quiet nil)
          (voice-lock-mode nil)
          (emacsvox-use-icons nil)
          (emacsvox-pronounce-table nil)
          (emacsvox-pronounce-personality nil)
          (context
           '(:module notmuch
             :mode notmuch-search-mode
             :mode-lineage (notmuch-search-mode special-mode)
             :occasion navigation
             :face-presentation-enabled t
             :voice-lock-enabled nil
             :icons-enabled nil))
          (emacsvox-aural-plan-presented-hook nil)
          presented
          writes)
      (setq
       emacsvox-aural-plan-presented-hook
       (list
        (lambda (plan)
          (push
           (emacsvox-aural-concrete-content-text
            (emacsvox-aural-concrete-plan-content plan))
           presented))))
      (cl-letf
          (((symbol-function 'process-live-p)
            (lambda (process) (eq process 'speech)))
           ((symbol-function 'process-send-string)
            (lambda (process command)
              (push (list process command) writes)))
           ((symbol-function 'run-with-idle-timer)
            (lambda (&rest _arguments) 'timer))
           ((symbol-function 'cancel-timer) #'ignore)
           ((symbol-function 'tts-voice-reset-code)
            (lambda () "RESET")))
        (dolist (text '("obsolete first" "obsolete second" "latest message"))
          (emacsvox-aural-submit
           text :facts '(:role heading) :context context))
        (should (= (hash-table-count emacsvox-aural--pending-deliveries) 1))
        (should-not emacsvox-aural-presentation-history)
        (should-not presented)
        (emacsvox-aural-flush-pending-deliveries 'speech))
      (let* ((writes (nreverse writes))
             (wire (mapconcat #'cadr writes "")))
        (should (= (cl-count "s\n" writes :key #'cadr :test #'equal) 3))
        (should (string-match-p "latest message" wire))
        (should-not (string-match-p "obsolete first" wire))
        (should-not (string-match-p "obsolete second" wire))
        (should (= (cl-count ?d wire) 1))
        (should (= (length emacsvox-aural-presentation-history) 1))
        (should
         (equal
          (emacsvox-aural-concrete-content-text
           (emacsvox-aural-concrete-plan-content
            (emacsvox-aural-presentation-record-plan
             (emacsvox-aural-last-presentation))))
          "latest message"))
        (should (equal presented '("latest message")))))))

(ert-deftest emacsvox-aural-history-stays-disabled-after-pending-delivery ()
  "A replaceable delivery cannot repopulate history disabled while pending."
  (emacsvox-test--with-transport-scheme
    (let ((emacsvox-aural--pending-deliveries
           (make-hash-table :test #'equal))
          (emacsvox-aural--delivery-sequence 0)
          (emacsvox-aural--submission-sequence 0)
          (tts-speaker-process 'speech)
          (tts-notify-process nil)
          (tts-quiet nil)
          (voice-lock-mode nil)
          (emacsvox-use-icons nil)
          (emacsvox-pronounce-table nil)
          (emacsvox-pronounce-personality nil)
          (context
           '(:module test
             :mode text-mode
             :mode-lineage (text-mode)
             :occasion navigation
             :face-presentation-enabled t
             :voice-lock-enabled nil
             :icons-enabled nil)))
      (cl-letf
          (((symbol-function 'process-live-p)
            (lambda (process) (eq process 'speech)))
           ((symbol-function 'process-send-string) #'ignore)
           ((symbol-function 'run-with-idle-timer)
            (lambda (&rest _arguments) 'timer))
           ((symbol-function 'cancel-timer) #'ignore)
           ((symbol-function 'tts-voice-reset-code)
            (lambda () "RESET")))
        (emacsvox-aural-submit "pending" :context context)
        (should (= (hash-table-count emacsvox-aural--pending-deliveries) 1))
        (setq emacsvox-aural-presentation-history-limit 0)
        (emacsvox-aural-flush-pending-deliveries 'speech))
      (should-not emacsvox-aural-presentation-history))))

(ert-deftest emacsvox-aural-submission-combines-one-object-and-legacy-actions ()
  "One native submission resolves object policy once around ordered adapters."
  (emacsvox-test--with-transport-scheme
    (emacsvox-test--transport-scheme
     '((:id heading-cue
        :match (:role heading)
        :render
        (:before
         ((:id semantic-heading :kind cue :cue new-mail
           :anchor object))))))
    (let* ((emacsvox-aural--submission-sequence 0)
           (context
            '(:module org
              :mode org-mode
              :mode-lineage (org-mode outline-mode text-mode)
              :occasion navigation
              :face-presentation-enabled t
              :voice-lock-enabled t
              :icons-enabled t))
           (content
            (concat
             (propertize
              "First"
              emacsvox-aural-facts-property
              '(:role heading :level 1))
             (propertize
              "Second"
              emacsvox-aural-facts-property
              '(:role heading :level 2))))
           spoken
           submission)
      (cl-letf
          (((symbol-function 'tts-speak)
            (lambda (text) (setq spoken text))))
        (setq
         submission
         (emacsvox-aural-submit
          content
          :facts '(:role heading)
          :context context
          :compatibility-actions
          (list
           (emacsvox-aural-compatibility-icon 'item)
           (emacsvox-aural-compatibility-icon 'button)
           (emacsvox-aural-compatibility-icon 'repeat-stop 'after)))))
      (should (emacsvox-aural-submission-p submission))
      (should
       (eq
        (emacsvox-aural-submission-lane submission)
        'main))
      (should
       (eq
        (emacsvox-aural-submission-interruption-policy submission)
        'lane))
      (should
       (eq
        (emacsvox-aural-submission-delivery-policy submission)
        'replaceable))
      (should
       (eq
        (emacsvox-aural-submission-replacement-key submission)
        'speaker))
      (should
       (eq spoken
           (emacsvox-aural-submission-prepared-content submission)))
      (let* ((plans (emacsvox-aural-submission-plans submission))
             (first (car plans))
             (last (car (last plans)))
             (all-before
              (apply
               #'append
               (mapcar #'emacsvox-aural-concrete-plan-before plans)))
             (all-after
              (apply
               #'append
               (mapcar #'emacsvox-aural-concrete-plan-after plans))))
        (should (= (length plans) 2))
        (should
         (equal
          (mapcar #'emacsvox-aural-concrete-plan-object-id plans)
          '((submission 1) (submission 1))))
        (should
         (equal
          (mapcar
           #'emacsvox-aural-concrete-action-cue
           (emacsvox-aural-concrete-plan-before first))
          '(item button new-mail)))
        (should
         (equal
          (mapcar
           #'emacsvox-aural-concrete-action-cue
           (emacsvox-aural-concrete-plan-after last))
          '(repeat-stop)))
        (should
         (= (cl-count 'new-mail all-before
                      :key #'emacsvox-aural-concrete-action-cue)
            1))
        (should
         (= (cl-count 'item all-before
                      :key #'emacsvox-aural-concrete-action-cue)
            1))
        (should
         (= (cl-count 'button all-before
                      :key #'emacsvox-aural-concrete-action-cue)
            1))
        (should
         (= (cl-count 'repeat-stop all-after
                      :key #'emacsvox-aural-concrete-action-cue)
            1))
        (should
         (equal
          (plist-get
           (emacsvox-aural-submission-facts submission)
           :events)
          '(activity-ended)))
        (should
         (equal
          (mapcar
           #'emacsvox-aural-concrete-action-id
           (cl-remove
            'semantic-heading
            (emacsvox-aural-concrete-plan-before first)
            :key #'emacsvox-aural-concrete-action-id))
          '(compatibility-item-1-legacy-cue
            compatibility-button-2-legacy-cue)))))))

(ert-deftest emacsvox-aural-submission-preserves-explicit-object-boundaries ()
  "A native multi-object submission keeps caller-supplied object identity."
  (emacsvox-test--with-transport-scheme
    (let* ((emacsvox-aural--submission-sequence 0)
           (context
            '(:module dired
              :mode dired-mode
              :mode-lineage (dired-mode special-mode)
              :occasion navigation
              :face-presentation-enabled t
              :voice-lock-enabled t
              :icons-enabled t))
           (content
            (concat
             (propertize
              "A"
              emacsvox-aural-object-property 'action
              emacsvox-aural-facts-property
              '(:level 1)
              emacsvox-aural-occasion-property 'state-change)
             (propertize
              "B"
              emacsvox-aural-object-property 'destination
              emacsvox-aural-facts-property
              '(:level 2)
              emacsvox-aural-occasion-property 'navigation)))
           submission)
      (cl-letf (((symbol-function 'tts-speak) #'ignore))
        (setq
         submission
         (emacsvox-aural-submit
          content
          :facts '(:role heading)
          :context context
          :compatibility-actions
          (list (emacsvox-aural-compatibility-icon 'mark-object)))))
      (let ((plans (emacsvox-aural-submission-plans submission)))
        (should (= (length plans) 2))
        (should
         (equal
          (mapcar #'emacsvox-aural-concrete-plan-object-id plans)
          '(action destination)))
        (should
         (equal
          (mapcar
           (lambda (plan)
             (plist-get
              (emacsvox-aural-concrete-plan-context plan) :occasion))
           plans)
          '(state-change navigation)))
        (should
         (equal
          (mapcar
           (lambda (plan)
             (plist-get (emacsvox-aural-concrete-plan-facts plan) :level))
           plans)
          '(1 2)))
        (should
         (equal
          (mapcar
           #'emacsvox-aural-concrete-action-cue
           (emacsvox-aural-concrete-plan-before (car plans)))
          '(mark-object)))
        (should-not
         (cl-find
          'mark-object
          (emacsvox-aural-concrete-plan-before (cadr plans))
          :key #'emacsvox-aural-concrete-action-cue))))))

(ert-deftest emacsvox-aural-submission-transforms-source-before-preparation ()
  "A source transformation and its concrete plans remain one snapshot."
  (emacsvox-test--with-transport-scheme
    (let* ((emacsvox-aural--submission-sequence 0)
           (emacsvox-aural-source-transform-function
            (lambda (text) (concat "label. " text)))
           (context
            '(:module test
              :mode text-mode
              :mode-lineage (text-mode)
              :occasion navigation
              :face-presentation-enabled t
              :voice-lock-enabled nil
              :icons-enabled nil))
           spoken
           submission)
      (cl-letf
          (((symbol-function 'tts-speak)
            (lambda (text) (setq spoken text))))
        (setq
         submission
         (emacsvox-aural-submit
          "content" :facts '(:role heading) :context context)))
      (should
       (equal
        (emacsvox-aural-submission-content submission)
        "label. content"))
      (should
       (eq
        spoken
        (emacsvox-aural-submission-prepared-content submission)))
      (should (emacsvox-aural-prepared-text-p spoken))
      (should (equal (substring-no-properties spoken) "label. content")))))

(ert-deftest emacsvox-aural-submission-opt-in-diagnostics-record-timing-and-text ()
  "Sensitive submission diagnostics should be complete and disabled by default."
  (emacsvox-test--with-transport-scheme
    (let* ((directory (make-temp-file "emacsvox-aural-diagnostics-" t))
           (file (expand-file-name "submissions.log" directory))
           (emacsvox-aural-diagnostic-log-file file)
           (emacsvox-aural--diagnostic-session-id "test-session-42")
           (emacsvox-aural-command-start-time (- (float-time) 0.05))
           (this-command (symbol-function 'forward-char))
           (context
            '(:module agent-shell
              :mode agent-shell-mode
              :mode-lineage (agent-shell-mode comint-mode)
              :occasion navigation
              :face-presentation-enabled t
              :voice-lock-enabled nil
              :icons-enabled nil))
           records)
      (unwind-protect
          (progn
            (cl-letf (((symbol-function 'tts-speak) #'ignore))
              (emacsvox-aural-submit
               "sensitive\ndiagnostic text" :context context))
            (with-temp-buffer
              (insert-file-contents file)
              (should (= (count-lines (point-min) (point-max)) 2))
              (goto-char (point-min))
              (condition-case nil
                  (while t (push (read (current-buffer)) records))
                (end-of-file nil)))
            (setq records (nreverse records))
            (should
             (equal
              (mapcar (lambda (record) (plist-get record :event)) records)
              '(submission-start submission-complete)))
            (should
             (equal
              (plist-get (car records) :content)
              "sensitive\ndiagnostic text"))
            (dolist (record records)
              (should (stringp (plist-get record :command))))
            (should
             (equal
              (mapcar (lambda (record) (plist-get record :session-id)) records)
              '("test-session-42" "test-session-42")))
            (should
             (equal
              (mapcar (lambda (record) (plist-get record :emacs-pid)) records)
              (list (emacs-pid) (emacs-pid))))
            (should (= (file-modes file) #o600))
            (should
             (> (plist-get (car records) :command-elapsed-ms) 0))
            (should
             (numberp
              (plist-get (cadr records) :submission-elapsed-ms)))
            (should
             (eq (plist-get (cadr records) :status) 'completed)))
        (delete-directory directory t)))))

(ert-deftest emacsvox-aural-submission-binds-its-id-through-dispatch ()
  "The transport can correlate a native submission with its wire dispatch."
  (emacsvox-test--with-transport-scheme
    (let ((emacsvox-aural--submission-sequence 0)
          observed-id
          submission)
      (cl-letf
          (((symbol-function 'tts-speak)
            (lambda (_text)
              (setq observed-id emacsvox-aural--current-submission-id))))
        (setq submission (emacsvox-aural-submit "correlated speech")))
      (should (= (emacsvox-aural-submission-id submission) 1))
      (should (= observed-id 1)))))

(ert-deftest emacsvox-aural-diagnostics-tighten-existing-log-permissions ()
  "Appending sensitive diagnostics should first secure an existing log."
  (let* ((file (make-temp-file "emacsvox-aural-diagnostics-"))
         (emacsvox-aural-diagnostic-log-file file))
    (unwind-protect
        (progn
          (set-file-modes file #o644)
          (emacsvox-aural-diagnostic-log-event 'test-event :content "private")
          (should (= (file-modes file) #o600)))
      (when (file-exists-p file) (delete-file file)))))

(ert-deftest emacsvox-aural-diagnostics-do-not-contend-for-editor-locks ()
  "Another Emacs's editing lock must not prompt or block diagnostic appends."
  (load "userlock" nil t)
  (dolist (scenario '(create append rotate))
    (let* ((directory (make-temp-file "emacsvox-aural-log-lock-" t))
           (file (expand-file-name "submissions.log" directory))
           (ready (expand-file-name "ready" directory))
           (emacsvox-aural-diagnostic-log-file file)
           (emacsvox-aural-diagnostic-log-max-bytes (and (eq scenario 'rotate) 1))
           (emacsvox-aural-last-diagnostic-log-error nil)
           (create-lockfiles t)
           holder prompted)
      (unwind-protect
          (progn
            (unless (eq scenario 'create)
              (write-region "existing record\n" nil file nil 'silent))
            (setq holder
                  (make-process
                   :name "emacsvox-test-log-lock-holder" :noquery t
                   :command
                   (list (expand-file-name invocation-name invocation-directory)
                         "-Q" "--batch" "--eval"
                         (prin1-to-string
                          `(progn
                             (lock-file ,file)
                             (write-region "ready" nil ,ready nil 'silent)
                             (sleep-for 30))))))
            (let ((deadline (+ (float-time) 5)))
              (while (and (not (file-exists-p ready))
                          (process-live-p holder) (< (float-time) deadline))
                (accept-process-output holder 0.02)))
            (should (file-exists-p ready))
            (let ((owner (file-locked-p file)))
              (should (stringp owner))
              (cl-letf (((symbol-function 'ask-user-about-lock)
                         (lambda (&rest _)
                           (setq prompted t)
                           (signal 'file-locked (list file owner)))))
                (should (emacsvox-aural-diagnostic-log-event 'shared-log-test :scenario scenario))
                (should-not prompted)
                (should-not emacsvox-aural-last-diagnostic-log-error)
                (should (equal (file-locked-p file) owner))
                (should create-lockfiles)
                (should (= (file-modes file) #o600))
                (with-temp-buffer
                  (insert-file-contents file)
                  (should (search-forward ":event shared-log-test" nil t)))
                ;; The same file still has normal protection outside logging.
                (should-error (write-region "normal edit" nil file t 'silent)
                              :type 'file-locked)
                (should prompted))))
        (when (and holder (process-live-p holder)) (delete-process holder))
        (delete-directory directory t)))))

(ert-deftest emacsvox-aural-diagnostics-interactive-toggle-remembers-file ()
  "The interactive toggle should enable, disable, and reuse its log file."
  (let* ((directory (make-temp-file "emacsvox-aural-toggle-" t))
         (file (expand-file-name "chosen.log" directory))
         (emacsvox-aural-diagnostic-log-file nil)
         (emacsvox-aural--diagnostic-log-toggle-file file)
         (emacsvox-aural-last-diagnostic-log-error 'stale-error))
    (unwind-protect
        (progn
          (emacsvox-aural-toggle-diagnostic-logging)
          (should (equal emacsvox-aural-diagnostic-log-file file))
          (should-not emacsvox-aural-last-diagnostic-log-error)
          (should (= (file-modes file) #o600))
          (with-temp-buffer
            (insert-file-contents file)
            (should (eq (plist-get (read (current-buffer)) :event)
                        'diagnostics-enabled)))
          (emacsvox-aural-toggle-diagnostic-logging)
          (should-not emacsvox-aural-diagnostic-log-file)
          (should (equal emacsvox-aural--diagnostic-log-toggle-file file))
          (emacsvox-aural-toggle-diagnostic-logging)
          (should (equal emacsvox-aural-diagnostic-log-file file)))
      (delete-directory directory t))))

(ert-deftest emacsvox-aural-diagnostics-rotate-and-bound-archives ()
  "Sensitive diagnostics should retain only the configured recent archives."
  (let* ((directory (make-temp-file "emacsvox-aural-diagnostics-" t))
         (file (expand-file-name "submissions.log" directory))
         (emacsvox-aural-diagnostic-log-file file)
         (emacsvox-aural-diagnostic-log-max-bytes 1)
         (emacsvox-aural-diagnostic-log-retained-files 2)
         (emacsvox-aural--diagnostic-session-id "rotation-test")
         (emacsvox-aural--diagnostic-rotation-sequence 0))
    (unwind-protect
        (progn
          (dotimes (index 4)
            (emacsvox-aural-diagnostic-log-event
             'rotation-test :index index :content "sensitive"))
          (let ((archives
                 (emacsvox-aural--diagnostic-archive-files file)))
            (should (= (length archives) 2))
            (should
             (equal
              (sort (mapcar #'file-name-nondirectory archives) #'string<)
              '("submissions.log.archive-rotation-test-000002"
                "submissions.log.archive-rotation-test-000003")))
            (should (= (file-modes file) #o600))
            (dolist (archive archives)
              (should (= (file-modes archive) #o600)))
            (with-temp-buffer
              (insert-file-contents file)
              (should (search-forward ":index 3" nil t)))))
      (delete-directory directory t))))

(ert-deftest emacsvox-aural-submission-records-one-exact-history-transaction ()
  "Clause and formatting runs remain exact inside one history transaction."
  (emacsvox-test--with-transport-scheme
    (let* ((emacsvox-aural--submission-sequence 0)
           (context
            '(:module org
              :mode org-mode
              :mode-lineage (org-mode outline-mode text-mode)
              :occasion navigation
              :face-presentation-enabled t
              :voice-lock-enabled t
              :icons-enabled t))
           (content
            (concat
             (propertize "First" 'personality 'voice-bolden)
             (propertize
              "Second" 'personality 'voice-animate 'pause 0.15)))
           queued)
      (cl-letf
          (((symbol-function 'tts-speak)
            (lambda (prepared)
              (with-temp-buffer
                (insert prepared)
                (let ((split
                       (next-single-property-change
                        (point-min)
                        emacsvox-aural-concrete-plan-property
                        (current-buffer)
                        (point-max))))
                  (tts-audio-format (point-min) split)
                  (tts-audio-format split (point-max))))))
           ((symbol-function 'tts-voice-reset-code)
            (lambda () "RESET"))
           ((symbol-function 'tts--protocol-queue-code) #'ignore)
           ((symbol-function 'tts--protocol-queue-text)
            (lambda (text) (push text queued)))
           ((symbol-function 'tts--protocol-silence) #'ignore))
        (emacsvox-aural-submit
         content :facts '(:role heading) :context context))
      (should (equal (nreverse queued) '("First" "Second")))
      (should (= (length emacsvox-aural-presentation-history) 1))
      (let* ((record (emacsvox-aural-last-presentation))
             (plans
              (emacsvox-aural-presentation-record-effective-plans
               record))
             (runs (emacsvox-aural-presentation-record-runs record)))
        (should (= (emacsvox-aural-presentation-record-transaction-id record) 1))
        (should (= (length plans) 2))
        (should-not (emacsvox-aural-presentation-record-run-id record))
        (should
         (equal
          (mapcar
           (lambda (plan)
             (emacsvox-aural-concrete-content-text
              (emacsvox-aural-concrete-plan-content plan)))
           plans)
          '("First" "Second")))
        (should
         (equal
          (mapcar (lambda (run) (nth 2 run)) runs)
          '(nil 0.15)))
        (should
         (equal
          (mapcar
           (lambda (plan)
             (plist-get
              (emacsvox-aural-concrete-plan-context plan)
              :presentation-transaction-id))
           plans)
          '(1 1)))))))

(ert-deftest emacsvox-aural-action-submission-queues-one-native-transaction ()
  "Action-only rules queue in order and retain one exact transaction."
  (emacsvox-test--with-transport-scheme
    (emacsvox-test--transport-scheme
     '((:id folded-heading
        :match (:role heading :state folded)
        :render
        (:before
         ((:id empty :kind tone :tone line-empty))
         :after
         ((:id trailing-gap :kind pause :duration 40))))))
    (let* ((emacsvox-aural--submission-sequence 0)
           (facts '(:role heading :state folded))
           (context
            (append
             (emacsvox-test--transport-context)
             '(:icons-enabled nil)))
           events
           submission)
      (cl-letf
          (((symbol-function 'emacsvox-aural--ensure-speaker)
            (lambda () (push 'ensure events)))
           ((symbol-function 'emacsvox-aural--protocol-presentation-tone)
            (lambda (pitch duration mode &optional gain shape)
                (should-not shape)
              (should (= (or gain 1) 1))
              (push (list 'tone pitch duration mode) events)))
           ((symbol-function 'tts--protocol-silence)
            (lambda (duration &optional _force)
              (push (list 'pause duration) events)))
           ((symbol-function 'tts--protocol-queue-text)
            (lambda (text)
              (ert-fail
               (format "Action-only submission queued content: %S" text))))
           ((symbol-function 'tts--protocol-dispatch)
            (lambda () (push 'dispatch events))))
        (setq
         submission
         (emacsvox-aural-submit-actions
          :facts facts
          :context context)))
      (should
       (equal
        (nreverse events)
        '(ensure (tone 130.8 150 overlay) (pause 40) dispatch)))
      (should (emacsvox-aural-submission-p submission))
      (should (= (emacsvox-aural-submission-id submission) 1))
      (should
       (eq
        (emacsvox-aural-submission-delivery-policy submission)
        'replaceable))
      (should
       (eq
        (emacsvox-aural-submission-replacement-key submission)
        'speaker))
      (should (equal (emacsvox-aural-submission-facts submission) facts))
      (should (equal (emacsvox-aural-submission-context submission) context))
      (should-not (emacsvox-aural-submission-content submission))
      (should-not
       (emacsvox-aural-submission-compatibility-actions submission))
      (should-not
       (emacsvox-aural-submission-prepared-content submission))
      (let* ((plans (emacsvox-aural-submission-plans submission))
             (plan (car plans))
             (record (emacsvox-aural-last-presentation)))
        (should (= (length plans) 1))
        (should
         (= (plist-get
             (emacsvox-aural-concrete-plan-context plan)
             :presentation-transaction-id)
            1))
        (should (= (length emacsvox-aural-presentation-history) 1))
        (should
         (= (emacsvox-aural-presentation-record-effective-transaction-id
             record)
            1))
        (let ((record-plan
               (car
                (emacsvox-aural-presentation-record-effective-plans record))))
          (should-not (eq record-plan plan))
          (should
           (equal
            (emacsvox-aural-concrete-plan-before record-plan)
            (emacsvox-aural-concrete-plan-before plan)))
          (should
           (equal
            (emacsvox-aural-concrete-plan-after record-plan)
            (emacsvox-aural-concrete-plan-after plan)))
          (should-not (emacsvox-aural-concrete-plan-degradations plan))
          (should-not
           (emacsvox-aural-concrete-plan-degradations record-plan)))))))

(ert-deftest emacsvox-aural-action-submission-merges-compatibility-cue ()
  "Action-only compatibility cues share semantic ordering and transaction."
  (emacsvox-test--with-transport-scheme
    (emacsvox-test--transport-scheme
     '((:id folded-heading
        :match (:role heading :state folded)
        :render
        (:before
         ((:id empty :kind tone :tone line-empty))
         :after
         ((:id trailing-gap :kind pause :duration 40))))))
    (let* ((emacsvox-aural--submission-sequence 0)
           (facts '(:role heading :state folded))
           (context
            (append
             (emacsvox-test--transport-context)
             '(:icons-enabled t)))
           events
           submission)
      (cl-letf
          (((symbol-function 'emacsvox-aural--ensure-speaker)
            (lambda () (push 'ensure events)))
           ((symbol-function 'emacsvox-queue-resource)
            (lambda (_resource) (push 'cue events)))
           ((symbol-function 'emacsvox-aural--protocol-presentation-tone)
            (lambda (pitch duration mode &optional gain shape)
                (should-not shape)
              (should (= (or gain 1) 1))
              (push (list 'tone pitch duration mode) events)))
           ((symbol-function 'tts--protocol-silence)
            (lambda (duration &optional _force)
              (push (list 'pause duration) events)))
           ((symbol-function 'tts--protocol-queue-text)
            (lambda (text)
              (ert-fail
               (format "Action-only submission queued content: %S" text))))
           ((symbol-function 'tts--protocol-dispatch)
            (lambda () (push 'dispatch events))))
        (setq
         submission
         (emacsvox-aural-submit-actions
          :facts facts
          :context context
          :compatibility-actions
          (list (emacsvox-aural-compatibility-icon 'item)))))
      (should
       (equal
        (nreverse events)
        '(ensure cue (tone 130.8 150 overlay) (pause 40) dispatch)))
      (should
       (equal
        (mapcar
         #'emacsvox-aural-compatibility-action-value
         (emacsvox-aural-submission-compatibility-actions submission))
        '(item)))
      (let* ((plan (car (emacsvox-aural-submission-plans submission)))
             (record (emacsvox-aural-last-presentation)))
        (should
         (equal
          (mapcar
           #'emacsvox-aural-concrete-action-kind
           (emacsvox-aural-concrete-plan-before plan))
          '(cue tone)))
        (should
         (equal
          (mapcar
           #'emacsvox-aural-concrete-action-kind
           (emacsvox-aural-concrete-plan-after plan))
          '(pause)))
        (should (= (length emacsvox-aural-presentation-history) 1))
        (should
         (= (emacsvox-aural-presentation-record-effective-transaction-id
             record)
            1))))))

(ert-deftest emacsvox-aural-action-submission-presents-enabled-cue ()
  "An enabled semantic cue uses the ordered transport and enters history."
  (emacsvox-test--with-transport-scheme
    (emacsvox-test--transport-scheme
     '((:id heading
        :match (:role heading)
        :render
        (:before ((:id item :kind cue :cue item))))))
    (let ((context
           (append
            (emacsvox-test--transport-context)
            '(:icons-enabled t)))
          events)
      (cl-letf
          (((symbol-function 'emacsvox-aural--ensure-speaker)
            (lambda () (push 'ensure events)))
           ((symbol-function 'emacsvox-queue-resource)
            (lambda (_resource) (push 'cue events)))
           ((symbol-function 'tts--protocol-dispatch)
            (lambda () (push 'dispatch events))))
        (emacsvox-aural-submit-actions
         :facts '(:role heading)
         :context context))
      (should (equal (nreverse events) '(ensure cue dispatch)))
      (should (= (length emacsvox-aural-presentation-history) 1)))))

(ert-deftest emacsvox-aural-action-submission-skips-disabled-cue ()
  "A cue-only result disabled at its source performs no lifecycle work."
  (emacsvox-test--with-transport-scheme
    (emacsvox-test--transport-scheme
     '((:id heading
        :match (:role heading)
        :render
        (:before ((:id item :kind cue :cue item))))))
    (let ((context
           (append
            (emacsvox-test--transport-context)
            '(:icons-enabled nil)))
          events
          submission)
      (cl-letf
          (((symbol-function 'emacsvox-aural--ensure-speaker)
            (lambda () (push 'ensure events)))
           ((symbol-function 'emacsvox-queue-resource)
            (lambda (_resource) (push 'cue events)))
           ((symbol-function 'tts--protocol-dispatch)
            (lambda () (push 'dispatch events))))
        (setq
         submission
         (emacsvox-aural-submit-actions
          :facts '(:role heading)
          :context context)))
      (should-not events)
      (should (= (length (emacsvox-aural-submission-plans submission)) 1))
      (should-not emacsvox-aural-presentation-history))))

(ert-deftest emacsvox-aural-action-submission-skips-empty-plan ()
  "An unmatched urgent action submission neither interrupts nor dispatches."
  (emacsvox-test--with-transport-scheme
    (emacsvox-test--transport-scheme nil)
    (let (events submission)
      (cl-letf
          (((symbol-function 'emacsvox-aural--ensure-speaker)
            (lambda () (push 'ensure events)))
           ((symbol-function 'tts--protocol-dispatch)
            (lambda () (push 'dispatch events))))
        (setq
         submission
         (emacsvox-aural-submit-actions
          :facts '(:role heading)
          :delivery-policy 'urgent
          :context
          (append
           (emacsvox-test--transport-context)
           '(:icons-enabled t)))))
      (should-not events)
      (should (= (length (emacsvox-aural-submission-plans submission)) 1))
      (should-not emacsvox-aural-presentation-history))))

(ert-deftest emacsvox-aural-action-submission-rejects-content ()
  "Action-only facts cannot smuggle even empty object content."
  (dolist (content '(nil ""))
    (should-error
     (emacsvox-aural-submit-actions
      :facts (list :role 'heading :content content)
      :context
      (append
       (emacsvox-test--transport-context)
       '(:icons-enabled t)))
     :type 'emacsvox-aural-submission-error)))

(ert-deftest emacsvox-speak-line-detects-semantic-conditions-in-order ()
  "Line classification preserves blank and punctuation-policy precedence."
  (let ((tts-punctuation-mode 'some)
        (emacsvox-emoji-naming-enabled t)
        (emacsvox-emoji-approved-sequences t))
    (dolist
        (case
         '(("" empty)
           (" \t" whitespace-only)
           ("---" separator)
           ("!@#" decorative)
           ("☃" nil)
           ;; A private-use character has no speech name.
           ("\uE000" unspeakable)
           ("text" nil)))
      (should
       (eq
        (emacsvox-speak--line-condition (car case))
        (cadr case)))))
  (let ((tts-punctuation-mode 'all))
    (should (eq (emacsvox-speak--line-condition "") 'empty))
    (should
     (eq
      (emacsvox-speak--line-condition " ")
      'whitespace-only))
    (dolist (line '("---" "!@#" "☃" "\uE000"))
      (should-not (emacsvox-speak--line-condition line)))))

(ert-deftest emacsvox-speak-blank-lines-ignore-mode-syntax ()
  "Line endings and spacing stay blank even when a mode changes their syntax."
  (with-temp-buffer
    (set-syntax-table (copy-syntax-table (syntax-table)))
    ;; Agent Shell and programming modes use comment-end syntax for newline.
    (modify-syntax-entry ?\n ">")
    (modify-syntax-entry ?\r "_")
    (modify-syntax-entry ?\t "_")
    (modify-syntax-entry ?x " ")
    (let ((tts-punctuation-mode 'all))
      (dolist (text '("\n\n\n" " \t\r\n" "\f" "\u00a0" "\u2003\u200b" "\u3000"))
        (should (eq (emacsvox-speak--line-condition text) 'whitespace-only)))
      (dolist (text '("x" " \nx\n" "content\n"))
        (should-not (emacsvox-speak--line-condition text))))))

(ert-deftest emacsvox-speak-line-uses-one-native-source-boundary ()
  "Physical line content and its source cue form one native submission."
  (with-temp-buffer
    (insert (propertize "line" 'auditory-icon 'item))
    (goto-char (point-min))
    (let ((emacsvox-show-point nil)
          (emacsvox-audio-indentation nil)
          (emacsvox-aural-submission-facts '(:events (focus-entered)))
          (emacsvox-aural-submission-context nil)
          (emacsvox-aural-submission-module nil)
          (emacsvox-aural-submission-occasion nil)
          (tts-punctuation-mode 'all)
          legacy-speech
          (stops 0)
          submission)
      (cl-letf
          (((symbol-function 'tts-stop)
            (lambda (&optional _all) (cl-incf stops)))
           ((symbol-function 'tts-speak)
            (lambda (text) (setq legacy-speech text)))
           ((symbol-function 'emacsvox-icon) #'ignore)
           ((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (setq submission (cons content arguments)))))
        (emacsvox-speak-line))
      (should-not legacy-speech)
      (should (zerop stops))
      (pcase-let* ((`(,content . ,arguments) submission)
                   (context (plist-get arguments :context))
                   (actions
                    (plist-get arguments :compatibility-actions)))
        (should (equal content "line"))
        (should-not (get-text-property 0 'auditory-icon content))
        (should
         (equal
          (plist-get arguments :facts)
          '(:events (focus-entered))))
        (should (eq (plist-get arguments :occasion) 'navigation))
        (should (eq (plist-get context :occasion) 'navigation))
        (should (= (length actions) 1))
        (should
         (eq
          (emacsvox-aural-compatibility-action-value (car actions))
          'item))))))

(ert-deftest emacsvox-show-point-marker-is-local-to-the-text-boundary ()
  "A real one-object submission keeps point tones and cues on their run."
  (emacsvox-test--with-transport-scheme
    (let ((context (emacsvox-test--transport-context)))
      (dolist (presentation '(tone earcon))
        (dolist
            (case '((before 1 before) (after 2 after)))
          (let* ((boundary (nth 0 case))
                 (offset (nth 1 case))
                 (phase (nth 2 case))
                 (text (copy-sequence "abc")))
            (add-text-properties
             offset (1+ offset)
             (list
              emacsvox-aural-facts-property
              (list
               :events '(point-located)
               :point-position (if (eq boundary 'after) 'end 'interior)
               :point-boundary boundary
               :point-presentation presentation))
             text)
            (let* ((submission
                    (cl-letf (((symbol-function 'tts-speak) #'ignore))
                      (emacsvox-aural-submit text :context context)))
                   (prepared
                    (emacsvox-aural-submission-prepared-content submission))
                   (plans
                    (mapcar
                     (lambda (position)
                       (emacsvox-aural-concrete-plan-at position prepared))
                     '(0 1 2)))
                   (point-plan
                    (emacsvox-aural-concrete-plan-at offset prepared))
                   (actions
                    (if (eq phase 'before)
                        (emacsvox-aural-concrete-plan-before point-plan)
                      (emacsvox-aural-concrete-plan-after point-plan))))
              (should
               (equal
                (mapcar #'emacsvox-aural-concrete-plan-object-id plans)
                (make-list
                 3 (emacsvox-aural-concrete-plan-object-id (car plans)))))
              (should (= (length actions) 1))
              (pcase presentation
                ('tone
                 (should
                  (eq
                   (emacsvox-aural-concrete-action-tone (car actions))
                   'point-marker-tone)))
                ('earcon
                 (should
                  (eq
                   (emacsvox-aural-concrete-action-cue (car actions))
                   'point-marker))))
              (should
               (eq
                (emacsvox-aural-concrete-action-anchor (car actions))
                'run))
              (should-not
               (if (eq phase 'before)
                   (emacsvox-aural-concrete-plan-after point-plan)
                 (emacsvox-aural-concrete-plan-before point-plan)))
              (let* ((runs
                      (cl-loop
                       for index from 0 below (length text)
                       collect
                       (list
                        (nth index plans)
                        (substring text index (1+ index))
                        nil)))
                     (envelope
                      (car
                       (emacsvox-aural--build-structured-timeline
                        1 1 runs)))
                     (wire-action
                      (seq-find
                       (lambda (action)
                         (equal
                          (plist-get action :type)
                          (if (eq presentation 'tone) "tone" "audio")))
                       (append (plist-get envelope :actions) nil)))
                     (wire-position (plist-get wire-action :position))
                     (spans (append (plist-get envelope :spans) nil)))
                (should wire-action)
                (let* ((wire-span-id (plist-get wire-position :span_id))
                       (wire-span-index
                        (cl-position
                         wire-span-id spans
                         :key (lambda (span) (plist-get span :id)))))
                  (should wire-span-index)
                  (let ((wire-boundary-offset
                         (+
                          (cl-loop
                           for span in (seq-take spans wire-span-index)
                           sum (string-bytes (plist-get span :text)))
                          (if (eq phase 'after)
                              (string-bytes
                               (plist-get (nth wire-span-index spans) :text))
                            0))))
                    (should
                     (= wire-boundary-offset
                        (if (eq phase 'before) offset (1+ offset))))))
                (should
                 (equal
                  (plist-get wire-position :affinity)
                  (symbol-name phase))))
              (dolist (index (remove offset '(0 1 2)))
                (let ((plan (emacsvox-aural-concrete-plan-at index prepared)))
                  (should-not (emacsvox-aural-concrete-plan-before plan))
                  (should-not
                   (emacsvox-aural-concrete-plan-after plan)))))))))))

(ert-deftest emacsvox-aural-leading-whitespace-keeps-boundary-actions-once ()
  "Skipping a run's whitespace retains its first cue and pause across clauses."
  (emacsvox-test--with-transport-scheme
    (dolist (prefix '("" " \t\n" "*** "))
      (with-temp-buffer
        (let ((tts-stop-immediately nil)
              (tts-handle-unicode nil)
              (tts-caps nil)
              (tts-punctuation-mode 'none)
              (tts-chunk-separator-syntax ".>)$\"")
              (emacsvox-pronounce-table nil)
              runs)
          (cl-letf
              (((symbol-function 'tts-speak) #'tts--speak-transaction)
               ((symbol-function 'tts--protocol-sync) #'ignore)
               ((symbol-function 'tts--protocol-dispatch) #'ignore)
               ((symbol-function 'emacsvox-aural-queue-concrete-runs)
                (lambda (new-runs)
                  (setq runs (append runs new-runs)))))
            (emacsvox-aural-submit
             (propertize (concat prefix "First sentence. Second sentence.")
                         'pause 0.15)
             :context (emacsvox-test--transport-context)
             :compatibility-actions
             (list
              (emacsvox-aural-compatibility-icon 'left)
              (emacsvox-aural-compatibility-icon 'right 'after))))
          (should (= (length runs) 2))
          (should
           (equal
            (mapcar (lambda (run) (string-trim (cadr run))) runs)
            '("First sentence." "Second sentence.")))
          (should
           (equal
            (mapcar
             (lambda (run)
               (mapcar #'emacsvox-aural-concrete-action-cue
                       (emacsvox-aural-concrete-plan-before (car run))))
             runs)
            '((left) nil)))
          (should
           (equal
            (mapcar
             (lambda (run)
               (mapcar #'emacsvox-aural-concrete-action-cue
                       (emacsvox-aural-concrete-plan-after (car run))))
             runs)
            '(nil (right))))
          (should (equal (mapcar #'caddr runs) '(0.15 nil)))
          (should
           (emacsvox-aural-concrete-plan-object-start-p (caar runs)))
          (should-not
           (emacsvox-aural-concrete-plan-object-start-p (caadr runs))))))))

(ert-deftest emacsvox-aural-clause-chunks-do-not-repeat-boundary-actions ()
  "Sentence chunking queues object boundary actions exactly once."
  (emacsvox-test--with-transport-scheme
    (when-let* ((scratch (get-buffer " *tts-scratch-buffer* ")))
      (kill-buffer scratch))
    (let* ((text
            (concat
             "The complete source run is clean. "
             "It has only baseline failures; all expected tests passed, "
             "with one existing skip. I am doing the final build check."))
           (context
            '(:module agent-shell
              :mode agent-shell-mode
              :mode-lineage (agent-shell-mode comint-mode)
              :occasion navigation
              :face-presentation-enabled t
              :voice-lock-enabled nil
              :icons-enabled t))
           (tts-speaker-process 'speaker)
           (tts-notify-process nil)
           (tts-stop-immediately nil)
           (tts-quiet nil)
           (tts-caps nil)
           (emacsvox-pronounce-table nil)
           (emacsvox-pronounce-personality nil)
           (point-offset (string-match "baseline" text))
           prepared
           events)
      (unwind-protect
          (progn
            (add-text-properties
             point-offset (1+ point-offset)
             (list
              emacsvox-aural-facts-property
              '(:events (point-located)
                :point-position interior
                :point-boundary before
                :point-presentation earcon))
             text)
            (cl-letf (((symbol-function 'tts-speak)
                       (lambda (value) (setq prepared value))))
              (emacsvox-aural-submit
               text
               :context context
               :compatibility-actions
               (list
                (emacsvox-aural-compatibility-icon 'left)
                (emacsvox-aural-compatibility-icon 'right 'after))))
            (cl-letf
                (((symbol-function 'process-live-p) (lambda (_) t))
                 ((symbol-function 'tts--protocol-sync) #'ignore)
                 ((symbol-function 'tts--protocol-dispatch) #'ignore)
                 ((symbol-function 'tts--protocol-queue-code) #'ignore)
                 ((symbol-function 'tts-voice-reset-code)
                  (lambda () "RESET"))
                 ((symbol-function 'tts--protocol-queue-text)
                  (lambda (payload) (push (list 'text payload) events)))
                 ((symbol-function 'tts--protocol-silence) #'ignore)
                 ((symbol-function 'emacsvox-aural-queue-concrete-action)
                  (lambda (action &optional _context)
                    (push
                     (list
                      'action
                      (emacsvox-aural-concrete-action-cue action)
                      (emacsvox-aural-concrete-action-anchor action))
                     events))))
              (let ((emacsvox-aural-submission-context context))
                (tts-speak prepared))))
        (when-let* ((scratch (get-buffer " *tts-scratch-buffer* ")))
          (kill-buffer scratch)))
      (setq events (nreverse events))
      (should (> (cl-count 'text events :key #'car) 2))
      (should
       (equal
        (seq-filter (lambda (event) (eq (car event) 'action)) events)
        '((action left object)
          (action point-marker run)
          (action right object))))
      (should (equal (car events) '(action left object)))
      (should (equal (car (last events)) '(action right object)))
      (let ((point-index
             (cl-position
              '(action point-marker run) events :test #'equal)))
        (should point-index)
        (should
         (seq-some
          (lambda (event)
            (and
             (eq (car event) 'text)
             (string-match-p "complete source run" (cadr event))))
          (seq-take events point-index)))
        (should
         (seq-some
          (lambda (event)
            (and
             (eq (car event) 'text)
             (string-match-p "baseline" (cadr event))))
          (seq-drop events (1+ point-index))))))))

(ert-deftest emacsvox-show-point-does-not-duplicate-blank-line-feedback ()
  "Empty and whitespace-only lines submit only their line condition."
  (dolist (case '(("" empty) (" \t" whitespace-only)))
    (with-temp-buffer
      (insert (car case))
      (goto-char (point-min))
      (let ((emacsvox-show-point t)
            (emacsvox-show-point-presentation 'tone)
            (emacsvox-audio-indentation nil)
            (tts-speaker-process 'speaker)
            (tts-quiet nil)
            submission)
        (cl-letf
            (((symbol-function 'process-live-p) (lambda (_) t))
             ((symbol-function 'emacsvox-icon) #'ignore)
             ((symbol-function 'emacsvox-aural-submit-actions)
              (lambda (&rest arguments) (setq submission arguments))))
          (emacsvox-speak-line-with-speaker
           (lambda (_) (ert-fail "Blank line should not submit content"))))
        (let ((facts (plist-get submission :facts)))
          (should (eq (plist-get facts :line-condition) (cadr case)))
          (should-not (plist-get facts :events))
          (should-not (plist-member facts :point-position))
          (should-not (plist-member facts :point-boundary))
          (should-not (plist-member facts :point-presentation)))))))

(ert-deftest emacsvox-speak-line-preserves-distinct-same-valued-icon ()
  "An excluded newline cue cannot remove a same-valued icon from line text."
  (with-temp-buffer
    (insert
     (propertize "a" 'auditory-icon 'item)
     "bc"
     (propertize "\n" 'auditory-icon 'item))
    (goto-char (point-min))
    (goto-char (line-end-position))
    (let ((emacsvox-show-point nil)
          (emacsvox-audio-indentation nil)
          (emacsvox-aural-submission-context nil)
          (tts-punctuation-mode 'all)
          submission)
      (cl-letf
          (((symbol-function 'tts-stop) #'ignore)
           ((symbol-function 'emacsvox-icon) #'ignore)
           ((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (setq submission (cons content arguments)))))
        (emacsvox-speak-line))
      (pcase-let* ((`(,content . ,arguments) submission)
                   (actions
                    (plist-get arguments :compatibility-actions)))
        (should (equal content "abc"))
        (should
         (eq (get-text-property 0 'auditory-icon content) 'item))
        (should (= (length actions) 1))
        (should
         (eq
          (emacsvox-aural-compatibility-action-value (car actions))
          'item))))))

(ert-deftest emacsvox-speak-line-replaces-one-complete-navigation-packet ()
  "Rapid physical movement keeps one stop and one complete packet per line."
  (emacsvox-test--with-transport-scheme
    (with-temp-buffer
      (insert
       (propertize "obsolete line" 'auditory-icon 'item)
       "\n"
       (propertize "latest line" 'auditory-icon 'item))
      (goto-char (point-min))
      (let ((emacsvox-aural--pending-deliveries
             (make-hash-table :test #'equal))
            (emacsvox-aural--delivery-sequence 0)
            (emacsvox-aural--submission-sequence 0)
            (emacsvox-show-point nil)
            (emacsvox-audio-indentation nil)
            (emacsvox-play-program nil)
            (emacsvox-use-icons t)
            (emacsvox-pronounce-table nil)
            (emacsvox-pronounce-personality nil)
            (tts-speaker-process 'speech)
            (tts-notify-process nil)
            (tts-stop-immediately t)
            (tts-stopped-hook nil)
            (tts-punctuation-mode 'all)
            (tts-quiet nil)
            (voice-lock-mode nil)
            writes)
        (cl-letf
            (((symbol-function 'process-live-p)
              (lambda (process) (eq process 'speech)))
             ((symbol-function 'process-send-string)
              (lambda (process command)
                (push (list process command) writes)))
             ((symbol-function 'run-with-idle-timer)
              (lambda (&rest _arguments) 'timer))
             ((symbol-function 'cancel-timer) #'ignore)
             ((symbol-function 'tts-voice-reset-code)
              (lambda () "RESET")))
          (emacsvox-speak-line)
          (forward-line 1)
          (emacsvox-speak-line)
          (should
           (equal
            (nreverse (copy-sequence writes))
            '((speech "s\n") (speech "s\n"))))
          (emacsvox-aural-flush-pending-deliveries 'speech))
        (let ((wire
               (mapconcat #'cadr (nreverse (copy-sequence writes)) "")))
          (should (= (cl-count "s\n" writes :key #'cadr :test #'equal) 2))
          (should (= (length writes) 3))
          (should (string-match-p "latest line" wire))
          (should-not (string-match-p "obsolete line" wire))
          (should (string-match-p "\nd\n\\'" wire)))))))

(ert-deftest emacsvox-speak-physical-line-keeps-after-cue-replaceable ()
  "An after cue follows only the physical line that survives replacement."
  (emacsvox-test--with-transport-scheme
    (with-temp-buffer
      (insert "obsolete history\nlatest history")
      (goto-char (point-min))
      (let ((emacsvox-aural--pending-deliveries
             (make-hash-table :test #'equal))
            (emacsvox-aural--delivery-sequence 0)
            (emacsvox-aural--submission-sequence 0)
            (emacsvox-show-point nil)
            (emacsvox-audio-indentation nil)
            (emacsvox-play-program nil)
            (emacsvox-use-icons t)
            (emacsvox-pronounce-table nil)
            (emacsvox-pronounce-personality nil)
            (tts-speaker-process 'speech)
            (tts-notify-process nil)
            (tts-stop-immediately t)
            (tts-stopped-hook nil)
            (tts-punctuation-mode 'all)
            (tts-quiet nil)
            (voice-lock-mode nil)
            writes)
        (cl-letf
            (((symbol-function 'process-live-p)
              (lambda (process) (eq process 'speech)))
             ((symbol-function 'process-send-string)
              (lambda (process command)
                (push (list process command) writes)))
             ((symbol-function 'run-with-idle-timer)
              (lambda (&rest _arguments) 'timer))
             ((symbol-function 'cancel-timer) #'ignore)
             ((symbol-function 'tts-voice-reset-code)
              (lambda () "RESET")))
          (dolist (position (list (point-min) (point-max)))
            (goto-char position)
            (emacsvox-speak--present-physical-line
             nil
             (list
              (emacsvox-aural-compatibility-icon 'item 'after))))
          (should
           (equal
            (nreverse (copy-sequence writes))
            '((speech "s\n") (speech "s\n"))))
          (emacsvox-aural-flush-pending-deliveries 'speech))
        (let* ((writes (nreverse writes))
               (wire (mapconcat #'cadr writes ""))
               (speech-position (string-match "latest history" wire))
               (cue-position (string-match "a .*item\\.ogg" wire)))
          (should (= (length writes) 3))
          (should-not (string-match-p "obsolete history" wire))
          (should speech-position)
          (should cue-position)
          (should (< speech-position cue-position))
          (should (string-match-p "\nd\n\\'" wire)))))))

(ert-deftest emacsvox-speak-visual-line-detects-blank-conditions ()
  "Visual-line classification distinguishes blank segments from wrap edges."
  (dolist
      (case
       '(("" empty)
         (" \t" whitespace-only)
         ("content" nil)))
    (with-temp-buffer
      (insert (car case))
      (goto-char (point-min))
      (visual-line-mode 1)
      (should
       (eq
        (emacsvox-speak--visual-line-condition)
        (cadr case)))))
  (with-temp-buffer
    (insert "content")
    (cl-letf
        (((symbol-function 'beginning-of-visual-line)
          (lambda (&rest _) (goto-char (point-max))))
         ((symbol-function 'end-of-visual-line) #'ignore))
      (should-not (emacsvox-speak--visual-line-condition))))
  (with-temp-buffer
    (insert
     (propertize
      "Codex> " 'field 'output 'rear-nonsticky '(field))
     "\n\n")
    (goto-char (point-min))
    (goto-char (line-end-position))
    (visual-line-mode 1)
    (should-not (emacsvox-speak--visual-line-condition)))
  (with-temp-buffer
    (insert "visible\n \ncontent")
    (goto-char (point-min))
    (cl-letf
        (((symbol-function 'beginning-of-visual-line)
          (lambda (&rest _) (goto-char (point-min))))
         ((symbol-function 'end-of-visual-line)
          (lambda (&rest _) (goto-char (point-max)))))
      (should-not (emacsvox-speak--visual-line-condition)))))

(ert-deftest emacsvox-speak-visual-line-uses-one-native-source-boundary ()
  "Visual-line content and its boundary cue form one native submission."
  (with-temp-buffer
    (insert "line")
    (goto-char (point-min))
    (visual-line-mode 1)
    (let ((emacsvox-show-point nil)
          (emacsvox-aural-submission-facts '(:events (focus-entered)))
          (emacsvox-aural-submission-context nil)
          (emacsvox-aural-submission-module nil)
          (emacsvox-aural-submission-occasion nil)
          legacy-speech
          (stops 0)
          submission)
      (cl-letf
          (((symbol-function 'beginning-of-visual-line)
            (lambda (&rest _) (goto-char (line-beginning-position))))
           ((symbol-function 'end-of-visual-line)
            (lambda (&rest _) (goto-char (line-end-position))))
           ((symbol-function 'tts-stop)
            (lambda (&optional _all) (cl-incf stops)))
           ((symbol-function 'tts-speak)
            (lambda (text) (setq legacy-speech text)))
           ((symbol-function 'emacsvox-icon) #'ignore)
           ((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (setq submission (cons content arguments)))))
        (emacsvox-speak-visual-line))
      (should-not legacy-speech)
      (should (zerop stops))
      (pcase-let* ((`(,content . ,arguments) submission)
                   (context (plist-get arguments :context))
                   (actions
                    (plist-get arguments :compatibility-actions)))
        (should (equal content "line"))
        (should
         (equal
          (plist-get arguments :facts)
          '(:events (focus-entered))))
        (should (eq (plist-get arguments :occasion) 'navigation))
        (should (eq (plist-get context :occasion) 'navigation))
        (should (= (length actions) 1))
        (should
         (eq
          (emacsvox-aural-compatibility-action-value (car actions))
          'left))))))

(ert-deftest emacsvox-speak-visual-line-captures-point-presentation-facts ()
  "Visual-line speech marks the same exact point character as physical lines."
  (with-temp-buffer
    (insert "visual")
    (goto-char (+ (point-min) 2))
    (visual-line-mode 1)
    (let ((emacsvox-show-point t)
          (emacsvox-show-point-presentation 'earcon)
          submission)
      (cl-letf
          (((symbol-function 'beginning-of-visual-line)
            (lambda (&rest _) (goto-char (line-beginning-position))))
           ((symbol-function 'end-of-visual-line)
            (lambda (&rest _) (goto-char (line-end-position))))
           ((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (setq submission (cons content arguments)))))
        (emacsvox-speak-visual-line))
      (let* ((content (car submission))
             (facts
              (get-text-property
               2 emacsvox-aural-facts-property content)))
        (should (equal (substring-no-properties content) "visual"))
        (should (equal (plist-get facts :events) '(point-located)))
        (should (eq (plist-get facts :point-position) 'interior))
        (should (eq (plist-get facts :point-boundary) 'before))
        (should (eq (plist-get facts :point-presentation) 'earcon))))))

(ert-deftest emacsvox-speak-visual-line-omits-redundant-blank-boundary ()
  "Blank visual lines submit their condition without a boundary cue."
  (dolist (text '("" " \t"))
    (with-temp-buffer
      (insert text)
      (goto-char (point-min))
      (visual-line-mode 1)
      (let ((emacsvox-show-point nil)
            (emacsvox-aural-submission-facts
             '(:role paragraph :content "stale text"))
            (emacsvox-aural-submission-context nil)
            (emacsvox-aural-submission-module nil)
            (emacsvox-aural-submission-occasion nil)
            legacy-speech
            (stops 0)
            submission
            submission-context)
        (cl-letf
            (((symbol-function 'beginning-of-visual-line)
              (lambda (&rest _) (goto-char (line-beginning-position))))
             ((symbol-function 'end-of-visual-line)
              (lambda (&rest _) (goto-char (line-end-position))))
             ((symbol-function 'process-live-p) (lambda (_process) t))
             ((symbol-function 'tts-stop)
              (lambda (&optional _all) (cl-incf stops)))
             ((symbol-function 'tts-speak)
              (lambda (spoken) (setq legacy-speech spoken)))
             ((symbol-function 'emacsvox-icon) #'ignore)
             ((symbol-function 'emacsvox-aural-submit-actions)
              (lambda (&rest arguments)
                (setq
                 submission arguments
                 submission-context
                 (copy-tree emacsvox-aural-submission-context)))))
          (emacsvox-speak-visual-line))
        (should-not legacy-speech)
        (should (zerop stops))
        (let ((facts (plist-get submission :facts))
              (actions (plist-get submission :compatibility-actions)))
          (should (eq (plist-get facts :role) 'paragraph))
          (should
           (eq
            (plist-get facts :line-condition)
            (if (string-empty-p text) 'empty 'whitespace-only)))
          (should-not (plist-member facts :content))
          (should
           (eq (plist-get submission-context :occasion) 'navigation))
          (should-not actions))))))

(ert-deftest emacsvox-speak-visual-line-replaces-one-complete-navigation-packet ()
  "Rapid visual movement keeps only the newest complete line packet."
  (emacsvox-test--with-transport-scheme
   (with-temp-buffer
     (insert "obsolete line\nlatest line")
     (goto-char (point-min))
     (visual-line-mode 1)
     (let ((emacsvox-aural--pending-deliveries
            (make-hash-table :test #'equal))
           (emacsvox-aural--delivery-sequence 0)
           (emacsvox-aural--submission-sequence 0)
           (emacsvox-show-point nil)
           (emacsvox-play-program nil)
           (emacsvox-use-icons t)
           (emacsvox-pronounce-table nil)
           (emacsvox-pronounce-personality nil)
           (tts-speaker-process 'speech)
           (tts-notify-process nil)
           (tts-stop-immediately t)
           (tts-stopped-hook nil)
           (tts-punctuation-mode 'all)
           (tts-quiet nil)
           (voice-lock-mode nil)
           writes)
       (cl-letf
           (((symbol-function 'beginning-of-visual-line)
             (lambda (&rest _) (goto-char (line-beginning-position))))
            ((symbol-function 'end-of-visual-line)
             (lambda (&rest _) (goto-char (line-end-position))))
            ((symbol-function 'process-live-p)
             (lambda (process) (eq process 'speech)))
            ((symbol-function 'process-send-string)
             (lambda (process command)
               (push (list process command) writes)))
            ((symbol-function 'run-with-idle-timer)
             (lambda (&rest _arguments) 'timer))
            ((symbol-function 'cancel-timer) #'ignore)
            ((symbol-function 'tts-voice-reset-code)
             (lambda () "RESET")))
         (emacsvox-speak-visual-line)
         (forward-line 1)
         (emacsvox-speak-visual-line)
         (should
          (equal
           (nreverse (copy-sequence writes))
           '((speech "s\n") (speech "s\n"))))
         (emacsvox-aural-flush-pending-deliveries 'speech))
       (let ((wire
              (mapconcat #'cadr (nreverse (copy-sequence writes)) "")))
         (should (= (cl-count "s\n" writes :key #'cadr :test #'equal) 2))
         (should (= (length writes) 3))
         (should (string-match-p "latest line" wire))
         (should-not (string-match-p "obsolete line" wire))
         (should (string-match-p "\nd\n\\'" wire)))))))

(ert-deftest emacsvox-speak-line-submits-first-class-condition-tones ()
  "Core line conditions compose with object facts and resolve to named tones."
  (emacsvox-test--with-transport-scheme
    (emacsvox-test--transport-scheme nil)
    (dolist
        (case
         '(("" empty line-empty 130.8)
           (" \t" whitespace-only line-whitespace 261.6)
           ("---" separator line-separator 523.3)
           ("!@#" decorative line-decoration 1047)
           ("☃" unspeakable line-unspeakable 2093)))
      (with-temp-buffer
        (insert (car case))
        (goto-char (point-min))
        (let ((emacsvox-show-point nil)
              (emacsvox-audio-indentation nil)
              (emacsvox-aural-presentation-history nil)
              (emacsvox-aural-submission-facts
               '(:role heading :content "stale object text"))
              ;; With naming off, a lone snowman uses the unspeakable tone.
              (emacsvox-emoji-naming-enabled nil)
              (emacsvox-aural-submission-context nil)
              (emacsvox-aural-submission-module nil)
              (emacsvox-aural-submission-occasion nil)
              (tts-punctuation-mode 'some)
              (tts-quiet nil)
              (tts-speaker-process 'speaker)
              events)
          (cl-letf
              (((symbol-function 'process-live-p)
                (lambda (process) (eq process 'speaker)))
               ((symbol-function 'tts-stop) #'ignore)
               ((symbol-function 'tts-initialize)
                (lambda ()
                  (ert-fail "Live line-tone transport was reinitialized")))
               ((symbol-function 'tts-speak)
                (lambda (&rest _)
                  (ert-fail "A line condition entered text speech")))
               ((symbol-function 'tts--protocol-queue-text)
                (lambda (text)
                  (ert-fail
                   (format "A line condition queued content: %S" text))))
               ((symbol-function 'emacsvox-aural--protocol-presentation-tone)
                (lambda (pitch duration mode &optional gain shape)
                (should-not shape)
                  (should (= (or gain 1) 1))
                  (push (list 'tone pitch duration mode) events)))
               ((symbol-function 'tts--protocol-dispatch)
                (lambda () (push 'dispatch events))))
            (emacsvox-speak-line))
          (should
           (equal
            (nreverse events)
            (list (list 'tone (nth 3 case) 150 'overlay) 'dispatch)))
          (let* ((record (emacsvox-aural-last-presentation))
                 (plan
                  (car
                   (emacsvox-aural-presentation-record-effective-plans
                    record)))
                 (facts (emacsvox-aural-concrete-plan-facts plan))
                 (tone
                  (car (emacsvox-aural-concrete-plan-before plan))))
            (should (eq (plist-get facts :role) 'heading))
            (should-not (plist-member facts :content))
            (should
             (eq
              (plist-get facts :line-condition)
              (nth 1 case)))
            (should
             (eq
              (emacsvox-aural-concrete-action-tone tone)
              (nth 2 case)))))))))

(ert-deftest emacsvox-speak-edit-operations-submit-first-class-tones ()
  "Core edit operations resolve named tones under the edit occasion."
  (emacsvox-test--with-transport-scheme
    (emacsvox-test--transport-scheme nil)
    (dolist
        (case
         '((deletion edit-deletion 500 75)
           (line-created edit-line-created 225 75)
           (uppercase edit-uppercase 800 100)
           (lowercase edit-lowercase 600 100)
           (capitalize edit-uppercase 800 100)))
      (let ((emacsvox-aural-presentation-history nil)
            (emacsvox-aural-submission-facts
             '(:role field :content "changed text"))
            (emacsvox-aural-submission-context nil)
            (emacsvox-aural-submission-module nil)
            (emacsvox-aural-submission-occasion nil)
            (tts-quiet nil)
            (tts-speaker-process 'speaker)
            events)
        (cl-letf
            (((symbol-function 'process-live-p)
              (lambda (process) (eq process 'speaker)))
             ((symbol-function 'tts-initialize)
              (lambda ()
                (ert-fail "Live edit transport was reinitialized")))
             ((symbol-function 'tts--protocol-queue-text)
              (lambda (text)
                (ert-fail
                 (format "Edit queued content: %S" text))))
             ((symbol-function 'emacsvox-aural--protocol-presentation-tone)
              (lambda (pitch duration mode &optional gain shape)
                (should-not shape)
                (should (= (or gain 1) 1))
                (push (list 'tone pitch duration mode) events)))
             ((symbol-function 'tts--protocol-dispatch)
              (lambda () (push 'dispatch events))))
          (emacsvox-speak-edit-operation (car case)))
        (should
         (equal
          (nreverse events)
          (list
           (list 'tone (nth 2 case) (nth 3 case) 'overlay)
           'dispatch)))
        (let* ((record (emacsvox-aural-last-presentation))
               (plan
                (car
                 (emacsvox-aural-presentation-record-effective-plans
                  record)))
               (facts (emacsvox-aural-concrete-plan-facts plan))
               (context (emacsvox-aural-concrete-plan-context plan))
               (tone (car (emacsvox-aural-concrete-plan-before plan))))
          (should-not (plist-member facts :role))
          (should-not (plist-member facts :content))
          (should (eq (plist-get facts :edit-operation) (car case)))
          (should (eq (plist-get context :occasion) 'edit))
          (should
           (eq
            (emacsvox-aural-concrete-action-tone tone)
            (nth 1 case))))))))

(ert-deftest emacsvox-speak-line-condition-preserves-legacy-silence ()
  "Quiet mode or an unavailable existing server still suppresses line tones."
  (dolist (state '((t t) (nil nil)))
    (let ((tts-quiet (car state))
          (tts-speaker-process 'speaker)
          submitted)
      (cl-letf
          (((symbol-function 'process-live-p)
            (lambda (_process) (cadr state)))
           ((symbol-function 'emacsvox-aural-submit-actions)
            (lambda (&rest _arguments) (setq submitted t))))
        (emacsvox-speak--present-line-condition 'empty))
      (should-not submitted))))

(defun emacsvox-test--tts-source-policy-result
    (text faces voice-lock source-icons scratch-icons)
  "Speak TEXT and summarize source policy at the real TTS scratch boundary.

FACES and VOICE-LOCK are the source presentation controls.
SOURCE-ICONS is the source buffer's local icon setting, while SCRATCH-ICONS
is the default inherited by a newly created TTS scratch buffer."
  (when-let* ((scratch (get-buffer " *tts-scratch-buffer* ")))
    (kill-buffer scratch))
  (let ((original-icons (default-value 'emacsvox-use-icons))
        (queue-plan (symbol-function 'emacsvox-aural-queue-concrete-plan))
        (tts-speaker-process 'speaker)
        (tts-stop-immediately nil)
        (tts-quiet nil)
        (emacsvox-pronounce-table nil)
        (emacsvox-pronounce-personality nil)
        summary
        resources)
    (unwind-protect
        (progn
          (set-default 'emacsvox-use-icons scratch-icons)
          (with-temp-buffer
            (setq-local voice-lock-mode voice-lock)
            (setq-local emacsvox-use-icons source-icons)
            (let ((emacsvox-aural-face-presentation-enabled faces))
              (cl-letf
                  (((symbol-function 'process-live-p) (lambda (_) t))
                   ((symbol-function 'tts-get-voice-command)
                    (lambda (voice) (format "<%s>" voice)))
                   ((symbol-function 'tts-voice-reset-code)
                    (lambda () "RESET"))
                   ((symbol-function 'tts--protocol-sync) #'ignore)
                   ((symbol-function 'tts--protocol-dispatch) #'ignore)
                   ((symbol-function 'tts--protocol-queue-code) #'ignore)
                   ((symbol-function 'tts--protocol-queue-text) #'ignore)
                   ((symbol-function 'tts--protocol-silence) #'ignore)
                   ((symbol-function 'emacsvox-queue-resource)
                    (lambda (resource) (push resource resources)))
                   ((symbol-function 'emacsvox-aural-queue-concrete-plan)
                    (lambda (concrete &optional final-text)
                      (setq
                       summary
                       (list
                        :context
                        (copy-tree
                         (emacsvox-aural-concrete-plan-context concrete))
                        :cues
                        (mapcar
                         #'emacsvox-aural-concrete-action-cue
                         (emacsvox-aural-concrete-plan-before concrete))
                        :voice-command
                        (emacsvox-aural-concrete-content-voice-command
                         (emacsvox-aural-concrete-plan-content concrete))))
                      (funcall queue-plan concrete final-text)))
                   ((symbol-function 'tts-move-across-a-chunk)
                    (lambda (&rest _)
                      (goto-char (point-max))
                      t)))
                (tts-speak text)))))
      (set-default 'emacsvox-use-icons original-icons)
      (when-let* ((scratch (get-buffer " *tts-scratch-buffer* ")))
        (kill-buffer scratch)))
    (append summary (list :resources (nreverse resources)))))

(ert-deftest emacsvox-aural-transport-captures-source-context ()
  "Source buffer, name, mode, module, and occasion are frozen together."
  (with-temp-buffer
    (rename-buffer "transport-source" t)
    (setq
     major-mode 'emacs-lisp-mode
     emacsvox-aural-module 'elisp
     voice-lock-mode t)
    (setq-local
     emacsvox-aural-buffer-rules
     '((:id source-rule
        :match (:role heading)
        :render (:content (:voice voice-bolden)))))
    (let ((context (emacsvox-aural-capture-context nil 'navigation)))
      (should (eq (plist-get context :source-buffer) (current-buffer)))
      (should
       (equal
        (plist-get context :source-buffer-name)
        "transport-source"))
      (should (eq (plist-get context :mode) 'emacs-lisp-mode))
      (should (eq (plist-get context :module) 'elisp))
      (should (eq (plist-get context :occasion) 'navigation))
      (should (plist-get context :face-presentation-enabled))
      (should (plist-get context :voice-lock-enabled))
      (should (plist-get context :icons-enabled))
      (should
       (equal
        (plist-get context :buffer-rules)
        emacsvox-aural-buffer-rules))
      (should-not
       (eq
        (plist-get context :buffer-rules)
        emacsvox-aural-buffer-rules)))))

(ert-deftest emacsvox-aural-transport-marks-interface-history-at-source ()
  "Aural UI capture policy is frozen before speech enters its scratch buffer."
  (with-temp-buffer
    (setq-local emacsvox-aural-ui-interface-buffer t)
    (let ((emacsvox-aural-history-record-interface-presentations nil))
      (should
       (plist-get
        (emacsvox-aural-capture-context 'aural-tools 'navigation)
        :history-recording-inhibited)))
    (let ((emacsvox-aural-history-record-interface-presentations t))
      (should-not
       (plist-get
        (emacsvox-aural-capture-context 'aural-tools 'navigation)
        :history-recording-inhibited)))))

(ert-deftest emacsvox-aural-transport-renders-templates-before-queueing ()
  "Semantic templates become concrete text at the source boundary."
  (emacsvox-test--with-transport-scheme
    (emacsvox-test--transport-scheme
     '((:id dynamic-heading
        :match (:role heading :requires (level))
        :render
        (:before
         ((:id heading-label :kind speech
           :text-template "Heading {level} is ready"))))))
    (let* ((facts '(:role heading :level 3 :content "Title"))
           (context (emacsvox-test--transport-context 'org-mode))
           (render (emacsvox-aural-resolve-active facts context))
           (concrete
            (emacsvox-aural-compile-plan render facts context)))
      (setf (plist-get facts :level) 9)
      (should
       (equal
        (mapcar
         #'emacsvox-aural-concrete-action-text
         (emacsvox-aural-concrete-plan-before concrete))
        '("Heading 3 is ready")))
      (should
       (equal
        (emacsvox-aural-concrete-plan-facts concrete)
        '(:role heading :level 3 :content "Title"))))))

(ert-deftest emacsvox-aural-transport-content-addresses-samples ()
  "Equal content shares an identifier and changed content gets a generation."
  (let* ((directory (make-temp-file "emacsvox-sample-id-" t))
         (first (expand-file-name "first.ogg" directory))
         (second (expand-file-name "second.ogg" directory)))
    (unwind-protect
        (progn
          (write-region "same" nil first nil 'silent)
          (write-region "same" nil second nil 'silent)
          (let ((one (emacsvox-aural-sample-id 'my-pack 'item first))
                (two (emacsvox-aural-sample-id 'my-pack 'item second)))
            (should (equal one two))
            (should (string-prefix-p "emacsvox-my-pack-item-" one))
            (write-region "changed" nil second nil 'silent)
            (should-not
             (equal
              one
              (emacsvox-aural-sample-id
               'my-pack 'item second)))))
      (delete-directory directory t))))

(ert-deftest emacsvox-aural-transport-caches-digests-by-file-generation ()
  "Canonical aliases share a digest until metadata or resources change."
  (let* ((directory (make-temp-file "emacsvox-digest-cache-" t))
         (resource (expand-file-name "item.ogg" directory))
         (alias (expand-file-name "alias.ogg" directory))
         (original (symbol-function 'secure-hash))
         (hashes 0)
         (emacsvox-aural--file-digest-cache
          (make-hash-table :test #'equal)))
    (unwind-protect
        (progn
          (write-region "one" nil resource nil 'silent)
          (make-symbolic-link resource alias)
          (cl-letf
              (((symbol-function 'secure-hash)
                (lambda (&rest arguments)
                  (cl-incf hashes)
                  (apply original arguments))))
            (let ((first (emacsvox-aural--file-digest resource)))
              (should (equal first (emacsvox-aural--file-digest resource)))
              (should (equal first (emacsvox-aural--file-digest alias)))
              (should (= hashes 1))
              (write-region "changed-size" nil resource nil 'silent)
              (should-not
               (equal first (emacsvox-aural--file-digest alias)))
              (should (= hashes 2))
              (run-hook-with-args
               'emacsvox-aural-resource-packs-changed-hook 'test-pack)
              (emacsvox-aural--file-digest alias)
              (should (= hashes 3)))))
      (delete-directory directory t))))

(ert-deftest emacsvox-aural-transport-freezes-volume-capability-policy ()
  "Unsupported volume is explicit and can be degraded or rejected."
  (emacsvox-test--with-transport-scheme
    (emacsvox-test--transport-scheme
     '((:id volume
        :match (:role heading)
        :render
        (:before
         ((:id label :kind speech :text "Heading" :volume 0.4))
         :content (:volume 0.7)))))
    (let* ((facts '(:role heading :content "Title"))
           (context (emacsvox-test--transport-context))
           (render (emacsvox-aural-resolve-active facts context))
           (plan (emacsvox-aural-compile-plan render facts context))
           (action (car (emacsvox-aural-concrete-plan-before plan)))
           (content (emacsvox-aural-concrete-plan-content plan)))
      (should (= (emacsvox-aural-concrete-action-requested-volume action)
                 0.4))
      (should
       (eq
        (emacsvox-aural-concrete-action-volume-capability action)
        'unsupported))
      (should (= (emacsvox-aural-concrete-content-requested-volume content)
                 0.7))
      (should
       (eq
        (emacsvox-aural-concrete-content-volume-capability content)
        'unsupported))
      (should
       (= 2
          (cl-count
           'unsupported-volume
           (emacsvox-aural-concrete-plan-degradations plan)
           :key (lambda (entry) (plist-get entry :reason)))))
      (let ((emacsvox-aural-unsupported-volume-policy 'reject))
        (should-error
         (emacsvox-aural-compile-plan render facts context)
         :type 'emacsvox-aural-transport-error)))))

(ert-deftest emacsvox-aural-transport-compiles-cues-and-palette-voices ()
  "Semantic cue and voice names become paths, sample IDs, and TTS commands."
  (emacsvox-test--with-transport-scheme
    (emacsvox-test--transport-scheme
     '((:id heading
        :match (:role heading)
        :render
        (:before ((:id item-cue :kind cue :cue item))
         :content (:voice bolden)))))
    (cl-letf (((symbol-function 'tts-get-voice-command)
               (lambda (voice) (format "<%s>" voice))))
      (let* ((facts '(:role heading :content "Title"))
             (context (emacsvox-test--transport-context))
             (render
              (emacsvox-aural-resolve-active facts context))
             (plan
              (emacsvox-aural-compile-plan render facts context))
             (cue (car (emacsvox-aural-concrete-plan-before plan))))
        (should
         (string-suffix-p
          "/packs/chimes/item.ogg"
          (emacsvox-aural-concrete-action-resource cue)))
        (should
         (string-prefix-p
          "emacsvox-chimes-item-"
          (emacsvox-aural-concrete-action-sample-id cue)))
        (should
         (equal
          (emacsvox-aural-concrete-content-voice-command
           (emacsvox-aural-concrete-plan-content plan))
          (emacsvox-test--transport-adapter-command
           'voice-bolden)))))))

(ert-deftest emacsvox-aural-transport-compiles-and-queues-named-tones ()
  "Named tones freeze protocol parameters and do not follow icon policy."
  (emacsvox-test--with-transport-scheme
    (emacsvox-test--transport-scheme
     '((:id empty-line
        :match (:role heading :state folded)
        :render
        (:before
         ((:id empty-tone :kind tone :tone line-empty))))))
    (let* ((facts '(:role heading :state folded :content ""))
           (context
            (plist-put
             (emacsvox-test--transport-context)
             :icons-enabled nil))
           (render (emacsvox-aural-resolve-active facts context))
           (plan (emacsvox-aural-compile-plan render facts context))
           (action (car (emacsvox-aural-concrete-plan-before plan)))
           events)
      (should (eq (emacsvox-aural-concrete-action-kind action) 'tone))
      (should (eq (emacsvox-aural-concrete-action-tone action) 'line-empty))
      (should (= (emacsvox-aural-concrete-action-pitch action) 130.8))
      (should (= (emacsvox-aural-concrete-action-duration action) 150))
      (should (emacsvox-aural-concrete-action-force action))
      (cl-letf
          (((symbol-function 'emacsvox-aural--protocol-presentation-tone)
            (lambda (pitch duration mode &optional gain shape)
                (should-not shape)
              (should (= (or gain 1) 1))
              (push (list pitch duration mode) events))))
        (emacsvox-aural-queue-concrete-action action context))
      (should (equal events '((130.8 150 overlay))))
      (should
       (string-match-p
        "tone line-empty at 130.8 Hz for 150 ms"
        (emacsvox-aural-describe-concrete-action action))))))

(ert-deftest emacsvox-aural-transport-freezes-fact-backed-tones ()
  "Dynamic tone facts become ordinary backend-ready pitch and duration."
  (emacsvox-test--with-transport-scheme
    (emacsvox-test--transport-scheme
     '((:id indentation-tone
        :match
        (:event indentation-located
         :requires
         (indentation-tone-pitch indentation-tone-duration))
        :render
        (:before
         ((:id dynamic-indentation-tone :kind tone
           :pitch (:fact indentation-tone-pitch)
           :duration (:fact indentation-tone-duration)
           :audio-mode insert))))))
    (let* ((facts
            '(:events (indentation-located)
              :indentation-tone-pitch 500.0
              :indentation-tone-duration 175
              :content "  value"))
           (context (emacsvox-test--transport-context))
           (render (emacsvox-aural-resolve-active facts context))
           (plan (emacsvox-aural-compile-plan render facts context))
           (action (car (emacsvox-aural-concrete-plan-before plan)))
           events)
      (should (eq (emacsvox-aural-concrete-action-kind action) 'tone))
      (should
       (eq
        (emacsvox-aural-concrete-action-tone action)
        'dynamic-indentation-tone))
      (should (= (emacsvox-aural-concrete-action-pitch action) 500.0))
      (should (= (emacsvox-aural-concrete-action-duration action) 175))
      (should
       (eq (emacsvox-aural-concrete-action-audio-mode action) 'insert))
      (should-not (emacsvox-aural-concrete-action-force action))
      (cl-letf
          (((symbol-function 'emacsvox-aural--protocol-presentation-tone)
            (lambda (pitch duration mode &optional gain shape)
                (should-not shape)
              (should (= (or gain 1) 1))
              (push (list pitch duration mode) events))))
        (emacsvox-aural-queue-concrete-action action context))
      (should (equal events '((500.0 175 insert)))))))

(ert-deftest emacsvox-aural-transport-emits-versioned-presentation-tones ()
  "Compatibility lowering retains fractional pitch and explicit clock mode."
  (let ((tts-speaker-process 'speaker)
        writes)
    (cl-letf
        (((symbol-function 'processp) (lambda (process) (eq process 'speaker)))
         ((symbol-function 'process-get)
          (lambda (_process property)
            (and
             (eq property emacsvox-aural--presentation-tone-process-property)
             1)))
         ((symbol-function 'emacsvox-aural--delivery-submit)
          (lambda (process command _kind _description &rest _private)
            (push (list process command) writes))))
      (emacsvox-aural--protocol-presentation-tone 297.3018 150 'insert)
      (emacsvox-aural--protocol-presentation-tone 880 35 'overlay))
    (should
     (equal
      (nreverse writes)
      '((speaker "emacsvox_tone 1 insert 297.3018 150\n")
        (speaker "emacsvox_tone 1 overlay 880 35\n"))))))

(ert-deftest emacsvox-aural-transport-lowers-unnegotiated-presentation-tones ()
  "Missing presentation-tone capability uses the ordered legacy command."
  (let ((tts-speaker-process 'speaker)
        writes)
    (cl-letf
        (((symbol-function 'processp) (lambda (_process) t))
         ((symbol-function 'process-get) (lambda (&rest _) nil))
         ((symbol-function 'emacsvox-aural--delivery-submit)
          (lambda (process command _kind _description &rest _private) (push (list process command) writes))))
      (emacsvox-aural--protocol-presentation-tone 297.3018 150 'insert)
      (emacsvox-aural--protocol-presentation-tone 880 35 'overlay))
    (should
     (equal
      (nreverse writes)
      '((speaker "t 297 150\n")
        (speaker "t 880 35\n"))))))

(ert-deftest emacsvox-aural-transport-rejects-invalid-presentation-tones ()
  "Invalid presentation-tone values are rejected before a process write."
  (let ((tts-speaker-process 'speaker)
        writes)
    (cl-letf
        (((symbol-function 'processp) (lambda (_process) t))
         ((symbol-function 'process-get) (lambda (&rest _) 1))
         ((symbol-function 'emacsvox-aural-delivery-send)
          (lambda (&rest arguments) (push arguments writes))))
      (dolist
          (arguments
           '((0 50 insert)
             (24001 50 insert)
             (440 0 insert)
             (440 60001 insert)
             (440 50 independent)))
        (should-error
         (apply #'emacsvox-aural--protocol-presentation-tone arguments)
         :type 'emacsvox-aural-transport-error)))
    (should-not writes)))

(ert-deftest emacsvox-aural-transport-rejects-unregistered-tones ()
  "An unknown tone cannot cross the concrete source boundary."
  (emacsvox-test--with-transport-scheme
    (emacsvox-test--transport-scheme
     '((:id unknown-tone
        :match (:role heading)
        :render
        (:before
         ((:id unknown :kind tone :tone not-registered))))))
    (let* ((facts '(:role heading :content "line"))
           (context (emacsvox-test--transport-context))
           (render (emacsvox-aural-resolve-active facts context)))
      (should-error
       (emacsvox-aural-compile-plan render facts context)
       :type 'emacsvox-aural-transport-error))))

(ert-deftest emacsvox-aural-transport-compiles-raw-acss ()
  "A raw ACSS style is named before the selected adapter compiles it."
  (let ((style (make-acss :average-pitch 4 :richness 6))
        events)
    (cl-letf (((symbol-function 'voice-from-acss)
               (lambda (value)
                 (push (list 'acss value) events)
                 'generated-voice))
              ((symbol-function 'emacsvox-aural-active-voice-capabilities)
               (lambda ()
                 '(:adapter test
                   :dimensions
                   (family average-pitch pitch-range stress richness))))
              ((symbol-function 'tts-get-voice-command)
               (lambda (voice)
                 (push (list 'adapter voice) events)
                 "<generated>")))
      (should
       (equal
        (emacsvox-aural-compile-voice style)
        "<generated>")))
    (should
     (equal
      (nreverse events)
      `((acss ,style) (adapter generated-voice))))))

(ert-deftest emacsvox-aural-transport-routes-explicit-palette-family-locally ()
  "A static route changes only a copied explicit palette family."
  (let ((definition
         '(:family paul :average-pitch 4 :pitch-range nil
           :stress 7 :richness nil)))
    (cl-letf
        (((symbol-function 'emacsvox-aural-routing-static-family)
          (lambda (logical requested)
            (should (eq logical 'aside))
            (should (eq requested 'paul))
            'outloud-v2)))
      (let ((routed
             (emacsvox-aural--route-palette-voice-definition
              'aside definition)))
        (should (eq (plist-get routed :family) 'outloud-v2))
        (should (= (plist-get routed :average-pitch) 4))
        (should (= (plist-get routed :stress) 7))
        (should (eq (plist-get definition :family) 'paul))))))

(ert-deftest emacsvox-aural-transport-compiles-named-base-and-partial-style ()
  "A named base and explicit overlay compile once with effective ACSS data."
  (let (generated adapter-calls)
    (cl-letf
        (((symbol-function 'emacsvox-aural-active-voice-capabilities)
          (lambda ()
            '(:adapter test
              :dimensions
              (family average-pitch pitch-range stress richness))))
         ((symbol-function 'voice-from-acss)
          (lambda (style)
            (setq generated style)
            'generated-overlay))
         ((symbol-function 'tts-get-voice-command)
          (lambda (voice)
            (push voice adapter-calls)
            (format "<%s>" voice))))
      (let* ((provenance
              '((preset . base-rule) (pitch-range . overlay-rule)))
             (compiled
              (emacsvox-aural-compile-voice-style
               '(:preset bolden :pitch-range 3)
               'acss-default
               provenance)))
        (should
         (equal
          (emacsvox-aural-compiled-voice-command compiled)
          (format
           "%s <generated-overlay>"
           (emacsvox-test--transport-adapter-command 'voice-bolden))))
        (should (equal (nreverse adapter-calls)
                       (list
                        (if (boundp 'voice-bolden)
                            (symbol-value 'voice-bolden)
                          'voice-bolden)
                        'generated-overlay)))
        (should (= (acss-pitch-range generated) 3))
        (should
         (= (plist-get
             (emacsvox-aural-compiled-voice-style compiled)
             :pitch-range)
            3))
        (should
         (equal
          (emacsvox-aural-compiled-voice-provenance compiled)
          provenance))
        (should-not
         (emacsvox-aural-compiled-voice-degradations compiled))))))

(ert-deftest emacsvox-aural-transport-legacy-personality-uses-custom-palette-entry ()
  "A legacy face personality follows its customized portable palette name."
  (emacsvox-test--with-transport-scheme
    (let ((emacsvox-aural-voice-palette-registry
           (copy-hash-table emacsvox-aural-voice-palette-registry))
          (emacsvox-aural-voice-palette-override 'custom-alias-fixture)
          (custom
           '(:family nil :average-pitch 6 :pitch-range nil :stress 4
             :richness nil :rate-offset -4 :gain nil :low-pass nil :high-pass 5
             :pan nil :reverb 5 :echo 0 :chorus 6))
          generated)
      (emacsvox-aural-register-voice-palette
       'custom-alias-fixture :summary "Custom alias fixture"
       :entries (list (cons 'lighten-extra custom)))
      (cl-letf
          (((symbol-function 'emacsvox-aural-active-voice-capabilities)
            (lambda ()
              '(:adapter omnivox
                :dimensions
                (average-pitch pitch-range stress richness rate-offset)
                :post-synthesis-dimensions
                (gain low-pass high-pass pan reverb echo chorus))))
           ((symbol-function 'voice-from-acss)
            (lambda (style)
              (setq generated style)
              'generated-lighten-extra))
           ((symbol-function 'tts-get-voice-command)
            (lambda (_) "<custom-lighten-extra>")))
        (let* ((voice-lock-mode t)
               (prepared
                (emacsvox-aural-prepare-text
                 (propertize
                  "prompt" 'personality 'voice-lighten-extra)))
               (content
                (emacsvox-aural-concrete-plan-content
                 (emacsvox-aural-concrete-plan-at 0 prepared))))
          (should
           (eq
            (emacsvox-aural-concrete-content-voice-request content)
            'lighten-extra))
          (should (= (acss-average-pitch generated) 6))
          (should (= (acss-stress generated) 4))
          (should
           (equal
            (emacsvox-aural-concrete-content-voice-style content)
            custom)))))))

(ert-deftest emacsvox-aural-transport-preset-nil-and-zero-retain-current-behavior ()
  "An explicit nil clears reported pitch without adding a reset command."
  (emacsvox-test--with-transport-scheme
    (let ((emacsvox-aural-voice-palette-registry
           (copy-hash-table emacsvox-aural-voice-palette-registry)))
      (emacsvox-aural-register-voice-palette
       'nil-contract :summary "Nil contract fixture"
       :entries '((base :family nil :average-pitch 6 :pitch-range 3 :stress 4 :richness 5)))
      (dolist (fixture '((absent 6 "<voice-1>" 1)
                         (nil nil "<voice-1>" 1)
                         (0 0 "<voice-1> <voice-2>" 2)))
        (pcase-let ((`(,override ,expected-pitch ,expected-command ,expected-count) fixture))
          (let ((calls 0))
            (cl-letf (((symbol-function 'emacsvox-aural-active-voice-capabilities)
                       (lambda () '(:adapter test :dimensions
                                    (family average-pitch pitch-range stress richness))))
                      ((symbol-function 'voice-from-acss)
                       (lambda (_) (intern (format "voice-%d" (cl-incf calls)))))
                      ((symbol-function 'tts-get-voice-command)
                       (lambda (voice) (format "<%s>" voice))))
              (let ((compiled (emacsvox-aural-compile-voice-style
                               (append '(:preset base)
                                       (unless (eq override 'absent)
                                         (list :average-pitch override)))
                               'nil-contract)))
                (should (equal (plist-get (emacsvox-aural-compiled-voice-style compiled)
                                          :average-pitch) expected-pitch))
                (should (equal (emacsvox-aural-compiled-voice-command compiled)
                               expected-command))
                (should (= calls expected-count))))))))))

(ert-deftest emacsvox-aural-transport-ignores-legacy-absolute-rate ()
  "Old rate zero is neutral and nonzero values request explicit retuning."
  (cl-letf
      (((symbol-function 'emacsvox-aural-active-voice-capabilities)
        (lambda () '(:adapter omnivox :dimensions (rate-offset)))))
    (let ((neutral (emacsvox-aural-compile-voice-style '(:rate 0)))
          (legacy (emacsvox-aural-compile-voice-style '(:rate 4))))
      (should-not
       (plist-member (emacsvox-aural-compiled-voice-style neutral) :rate))
      (should-not (emacsvox-aural-compiled-voice-degradations neutral))
      (should-not
       (plist-member (emacsvox-aural-compiled-voice-style legacy) :rate))
      (should
       (eq
        (plist-get
         (car (emacsvox-aural-compiled-voice-degradations legacy)) :reason)
        'legacy-absolute-rate)))))

(ert-deftest emacsvox-aural-transport-preserves-or-degrades-relative-rate ()
  "Relative rate remains portable and visibly degrades without support."
  (dolist (case '(((rate-offset) nil) (() unsupported-voice-dimension)))
    (cl-letf
        (((symbol-function 'emacsvox-aural-active-voice-capabilities)
          (lambda () `(:adapter test :dimensions ,(car case)))))
      (let* ((compiled
              (emacsvox-aural-compile-voice-style '(:rate-offset 4)))
             (degradation
              (car (emacsvox-aural-compiled-voice-degradations compiled))))
        (should (= (plist-get
                    (emacsvox-aural-compiled-voice-style compiled)
                    :rate-offset)
                   4))
        (should (eq (plist-get degradation :reason) (cadr case)))))))

(ert-deftest emacsvox-aural-transport-records-unsupported-voice-dimension ()
  "Unsupported explicit ACSS data degrades to the adapter default visibly."
  (cl-letf
      (((symbol-function 'emacsvox-aural-active-voice-capabilities)
        (lambda ()
          '(:adapter limited :dimensions (average-pitch)))))
    (let* ((compiled
            (emacsvox-aural-compile-voice-style '(:richness 8)))
           (degradation
            (car
             (emacsvox-aural-compiled-voice-degradations compiled))))
      (should-not (emacsvox-aural-compiled-voice-command compiled))
      (should-not
       (plist-get
        (emacsvox-aural-compiled-voice-style compiled) :richness))
      (should
       (eq
        (plist-get degradation :reason)
        'unsupported-voice-dimension))
      (should (eq (plist-get degradation :dimension) 'richness))
      (should (eq (plist-get degradation :adapter) 'limited)))))

(ert-deftest emacsvox-aural-transport-uses-adapter-owned-voice-capabilities ()
  "The aural layer consumes the descriptor selected by the TTS adapter."
  (let ((tts-voice-capabilities-function
         (lambda ()
           '(:adapter selected
             :source static
             :family-selection unsupported
             :dimensions (average-pitch)))))
    (let ((capabilities (emacsvox-aural-active-voice-capabilities)))
      (should (eq (plist-get capabilities :adapter) 'selected))
      (should (equal (plist-get capabilities :dimensions)
                     '(average-pitch))))))

(ert-deftest emacsvox-aural-transport-portable-family-follows-synth ()
  "A generic family is realized by the active adapter on every compile."
  (let ((cases
         '(((:adapter outloud
             :family-selection enumerated
             :families
             ((outloud-v2 :label "Adult female 1" :generic (female)))
             :dimensions (family))
            . outloud-v2)
           ((:adapter dectalk
             :family-selection enumerated
             :families
             ((betty :label "Beautiful Betty" :generic (female)))
             :dimensions (family))
            . betty))))
    (dolist (case cases)
      (let (generated)
        (cl-letf
            (((symbol-function 'emacsvox-aural-active-voice-capabilities)
              (lambda () (copy-tree (car case))))
             ((symbol-function 'voice-from-acss)
              (lambda (style)
                (setq generated style)
                'generated-family))
             ((symbol-function 'tts-get-voice-command)
              (lambda (_) "<family>")))
          (let ((compiled
                 (emacsvox-aural-compile-voice-style
                  '(:family female))))
            (should
             (eq
              (plist-get
               (emacsvox-aural-compiled-voice-style compiled)
               :family)
              (cdr case)))
            (should (equal
                     (emacsvox-aural-compiled-voice-command compiled)
                     "<family>"))))
        (should (eq (acss-family generated) (cdr case)))))))

(ert-deftest emacsvox-aural-transport-degrades-unavailable-exact-family ()
  "An adapter-specific family falls back visibly after a synth change."
  (cl-letf
      (((symbol-function 'emacsvox-aural-active-voice-capabilities)
        (lambda ()
          '(:adapter dectalk
            :family-selection enumerated
            :families
            ((paul :generic (male)) (betty :generic (female)))
            :dimensions (family)))))
    (let* ((compiled
            (emacsvox-aural-compile-voice-style
             '(:family outloud-v7)))
           (degradation
            (car (emacsvox-aural-compiled-voice-degradations compiled))))
      (should-not (emacsvox-aural-compiled-voice-command compiled))
      (should-not
       (plist-get
        (emacsvox-aural-compiled-voice-style compiled)
        :family))
      (should
       (eq (plist-get degradation :reason)
           'unavailable-voice-family))
      (should (eq (plist-get degradation :adapter) 'dectalk))
      (should (eq (plist-get degradation :requested) 'outloud-v7))
      (should (equal (plist-get degradation :available) '(paul betty))))))

(ert-deftest emacsvox-aural-spatial-reduces-azimuth-to-stereo ()
  "Listener-relative azimuth uses the documented sine stereo fallback."
  (should
   (= (emacsvox-aural-spatial-requested-balance '(:azimuth 90)) 1.0))
  (should
   (= (emacsvox-aural-spatial-requested-balance '(:azimuth -90)) -1.0))
  (should
   (<
    (abs
     (emacsvox-aural-spatial-requested-balance '(:azimuth 180)))
    0.000001)))

(ert-deftest emacsvox-aural-transport-centers-unsupported-spatial-output ()
  "Unsupported speech and ordered cue transports degrade predictably."
  (emacsvox-test--with-transport-scheme
    (emacsvox-test--transport-scheme
     '((:id spatial-heading
        :match (:role heading)
        :render
        (:before
         ((:id cue :kind cue :cue item :space (:balance -0.5))
          (:id label :kind speech :text "Heading"
           :space (:balance 0.25)))
         :content (:space (:azimuth 90))))))
    (let* ((emacsvox-aural-speech-balance-function nil)
           (emacsvox-aural-queued-cue-balance-function nil)
           (facts '(:role heading :content "Title"))
           (context (emacsvox-test--transport-context))
           (plan
            (emacsvox-aural-compile-plan
             (emacsvox-aural-resolve-active facts context)
             facts context))
           (before (emacsvox-aural-concrete-plan-before plan))
           (content (emacsvox-aural-concrete-plan-content plan))
           (reasons
            (mapcar
             (lambda (entry) (plist-get entry :reason))
             (emacsvox-aural-concrete-plan-degradations plan))))
      (should
       (equal (mapcar #'emacsvox-aural-concrete-action-balance before)
              '(0.0 0.0)))
      (should (= (emacsvox-aural-concrete-content-balance content) 0.0))
      (should (= (cl-count 'backend-centered reasons) 3))
      (should (memq 'azimuth-reduced-to-stereo reasons)))))

(ert-deftest emacsvox-aural-transport-spatial-adapters-preserve-order ()
  "Speech balance brackets text and an ordered cue adapter stays in sequence."
  (emacsvox-test--with-transport-scheme
    (emacsvox-test--transport-scheme
     '((:id spatial-heading
        :match (:role heading)
        :render
        (:before
         ((:id label :kind speech :text "Heading"
           :space (:balance -0.5))
          (:id cue :kind cue :cue item :space (:balance 0.25)))
         :content (:space (:balance 1.0))))))
    (let ((emacsvox-aural-spatial-maximum-separation 0.75)
          (emacsvox-aural-spatial-remapping 'normal)
          events)
      (cl-letf
          (((symbol-function 'tts-voice-reset-code) (lambda () "RESET"))
           ((symbol-function 'tts--protocol-queue-code)
            (lambda (code) (push (list 'code code) events)))
           ((symbol-function 'tts--protocol-queue-text)
            (lambda (text) (push (list 'text text) events))))
        (let ((emacsvox-aural-speech-balance-function
               (lambda (balance)
                 (push (list 'speech-balance balance) events)))
              (emacsvox-aural-queued-cue-balance-function
               (lambda (resource balance)
                 (push
                  (list 'cue (file-name-base resource) balance)
                  events))))
          (let* ((facts '(:role heading :content "Title"))
                 (context (emacsvox-test--transport-context))
                 (plan
                  (emacsvox-aural-compile-plan
                   (emacsvox-aural-resolve-active facts context)
                   facts context)))
            (emacsvox-aural-queue-concrete-plan plan)
            (should
             (equal
              (nreverse events)
              '((speech-balance -0.5)
                (text "Heading")
                (speech-balance 0.0)
                (cue "item" 0.25)
                (code "RESET")
                (speech-balance 0.75)
                (text "Title")
                (speech-balance 0.0))))
            (should
             (memq
              'maximum-separation
              (mapcar
               (lambda (entry) (plist-get entry :reason))
               (emacsvox-aural-concrete-plan-degradations plan))))))))))

(ert-deftest emacsvox-aural-transport-honors-independent-spatial-controls ()
  "Speech and cue controls, remapping, and maximum separation compose."
  (let ((emacsvox-aural-spatial-enabled t)
        (emacsvox-aural-spatial-speech-enabled nil)
        (emacsvox-aural-spatial-cue-enabled t)
        (emacsvox-aural-spatial-remapping 'reverse)
        (emacsvox-aural-spatial-maximum-separation 0.4))
    (should
     (equal
      (emacsvox-aural-spatial-apply-user-policy 0.8 'speech)
      '(:balance 0.0 :reasons (speech-spatialization-disabled))))
    (should
     (equal
      (emacsvox-aural-spatial-apply-user-policy 0.8 'cue)
      '(:balance -0.4 :reasons (user-remapping maximum-separation))))))

(ert-deftest emacsvox-aural-transport-mono-output-centers-with-reason ()
  "A declared mono output overrides otherwise spatial-capable adapters."
  (let ((emacsvox-aural-spatial-output 'mono)
        (emacsvox-aural-speech-balance-function #'ignore))
    (let ((compiled
           (emacsvox-aural--compile-space
            '(:balance -0.6) 'speech 'speech nil '(:content t))))
      (should (= (plist-get compiled :balance) 0.0))
      (should (eq (plist-get compiled :capability) 'mono))
      (should
       (eq
        (plist-get (car (plist-get compiled :degradations)) :reason)
        'mono-output)))))

(ert-deftest emacsvox-aural-transport-does-not-double-spatialize-assets ()
  "A pre-spatialized resource is played unchanged despite a rule request."
  (emacsvox-test--with-transport-scheme
    (let ((emacsvox-sounds-current-pack '3d)
          (emacsvox-aural-queued-cue-balance-function #'ignore))
      (emacsvox-test--transport-scheme
       '((:id cue
          :match (:role heading)
          :render
          (:before
           ((:id item :kind cue :cue item :space (:balance 0.8)))))))
      (let* ((facts '(:role heading))
             (context (emacsvox-test--transport-context))
             (plan
              (emacsvox-aural-compile-plan
               (emacsvox-aural-resolve-active facts context)
               facts context))
             (cue (car (emacsvox-aural-concrete-plan-before plan))))
        (should (= (emacsvox-aural-concrete-action-balance cue) 0.0))
        (should
         (eq
          (plist-get
           (car (emacsvox-aural-concrete-plan-degradations plan))
           :reason)
          'pre-spatialized-resource))))))

(ert-deftest emacsvox-aural-transport-distinguishes-local-and-queued-cues ()
  "The same cue can spatialize in local SoX and center on the server."
  (emacsvox-test--with-transport-scheme
    (emacsvox-test--transport-scheme
     '((:id cue
        :match (:role heading)
        :render
        (:before
         ((:id item :kind cue :cue item :space (:balance -0.75)))))))
    (let* ((facts '(:role heading))
           (context (emacsvox-test--transport-context))
           (render (emacsvox-aural-resolve-active facts context))
           (sox-play "/usr/bin/play")
           (emacsvox-play-program sox-play)
           (emacsvox-aural-queued-cue-balance-function nil)
           (local (emacsvox-aural-compile-plan
                   render facts context 'local-cue))
           (queued (emacsvox-aural-compile-plan
                    render facts context 'queued-cue)))
      (should
       (= -0.75
          (emacsvox-aural-concrete-action-balance
           (car (emacsvox-aural-concrete-plan-before local)))))
      (should
       (= 0.0
          (emacsvox-aural-concrete-action-balance
           (car (emacsvox-aural-concrete-plan-before queued))))))))

(ert-deftest emacsvox-aural-transport-queues-one-strict-order ()
  "Before actions, styled content, and after actions share one ordered queue."
  (emacsvox-test--with-transport-scheme
    (emacsvox-test--transport-scheme
     '((:id complete-heading
        :match (:role heading)
        :render
        (:before
         ((:id label :kind speech :text "Heading" :voice annotate)
          (:id cue :kind cue :cue item)
          (:id gap :kind pause :duration 40))
         :content (:voice bolden)
         :after
         ((:id state :kind speech :text "folded"))))))
    (let* ((facts '(:role heading :content "Title"))
           (context (emacsvox-test--transport-context))
           events)
      (cl-letf (((symbol-function 'tts-get-voice-command)
                 (lambda (voice) (format "<%s>" voice)))
                ((symbol-function 'tts-voice-reset-code)
                 (lambda () "RESET"))
                ((symbol-function 'tts--protocol-queue-code)
                 (lambda (code) (push (list 'code code) events)))
                ((symbol-function 'tts--protocol-queue-text)
                 (lambda (text) (push (list 'text text) events)))
                ((symbol-function 'tts--protocol-silence)
                 (lambda (duration &optional _force)
                   (push (list 'pause duration) events)))
                ((symbol-function 'emacsvox-queue-resource)
                 (lambda (resource)
                   (push
                    (list 'cue (file-name-base resource))
                    events))))
        (emacsvox-aural-queue-concrete-plan
         (emacsvox-aural-compile-plan
          (emacsvox-aural-resolve-active facts context)
          facts context)))
      (should
       (equal
        (nreverse events)
        `((code
           ,(emacsvox-test--transport-adapter-command
             'voice-annotate))
          (text "Heading")
          (code "RESET")
          (cue "item")
          (pause 40)
          (code "RESET")
          (code
           ,(emacsvox-test--transport-adapter-command
             'voice-bolden))
          (text "Title")
          (code "RESET")
          (text "folded")))))))

(ert-deftest emacsvox-aural-transport-retains-bounded-data-only-history ()
  "Actually queued payloads retain provenance without retaining buffers."
  (emacsvox-test--with-transport-scheme
    (let ((emacsvox-aural-presentation-history-limit 2))
      (with-temp-buffer
        (rename-buffer "aural-history-source" t)
        (goto-char (point-min))
        (let* ((facts '(:role heading :content "source"))
               (context (emacsvox-aural-capture-context nil 'continuous))
               (render (emacsvox-aural-resolve-active facts context))
               (plan (emacsvox-aural-compile-plan render facts context)))
          (setf (emacsvox-aural-concrete-plan-object-id plan) 'paragraph-1)
          (setf (emacsvox-aural-concrete-plan-run-id plan) 2)
          (cl-letf
              (((symbol-function 'tts-voice-reset-code)
                (lambda () "RESET"))
               ((symbol-function 'tts--protocol-queue-code) #'ignore)
               ((symbol-function 'tts--protocol-queue-text) #'ignore))
            (emacsvox-aural-queue-concrete-plan plan "first")
            (emacsvox-aural-queue-concrete-plan plan "second")
            (emacsvox-aural-queue-concrete-plan plan "third"))))
      (should (= (length emacsvox-aural-presentation-history) 2))
      (let* ((record (emacsvox-aural-last-presentation))
             (plan (emacsvox-aural-presentation-record-plan record))
             (context (emacsvox-aural-concrete-plan-context plan)))
        (should (equal
                 (emacsvox-aural-presentation-record-source-buffer-name
                  record)
                 "aural-history-source"))
        (should (eq
                 (emacsvox-aural-presentation-record-object-id record)
                 'paragraph-1))
        (should (= (emacsvox-aural-presentation-record-run-id record) 2))
        (should
         (equal
          (emacsvox-aural-concrete-content-text
           (emacsvox-aural-concrete-plan-content plan))
          "third"))
        (should
         (equal
          (emacsvox-aural-presentation-record-payload-preview record)
          "third"))
        (should
         (= (emacsvox-aural-presentation-record-payload-character-count record)
            5))
        (should
         (= (emacsvox-aural-presentation-record-payload-byte-count record) 5))
        (should-not
         (emacsvox-aural-presentation-record-payload-truncated-p record))
        (should
         (string-match-p
          "\\`[[:xdigit:]]\\{64\\}\\'"
          (emacsvox-aural-presentation-record-payload-sha256 record)))
        (should-not (plist-get context :source-buffer))
        (cl-labels
            ((retains-buffer-p
              (value)
              (cond
               ((bufferp value) t)
               ((stringp value) nil)
               ((consp value)
                (or
                 (retains-buffer-p (car value))
                 (retains-buffer-p (cdr value))))
               ((vectorp value)
                (seq-some #'retains-buffer-p value))
               (t nil))))
          (should-not (retains-buffer-p record)))))))

(ert-deftest emacsvox-aural-history-bounds-unicode-payload-with-full-digest ()
  "Large history keeps one UTF-8-safe preview while digesting all speech."
  (let ((emacsvox-aural--history-preview-max-bytes 12)
        (emacsvox-aural-presentation-history-limit 2)
        (emacsvox-aural-presentation-history nil)
        (emacsvox-aural--presentation-sequence 0))
    (cl-labels
        ((make-plan
          (content-text)
          (emacsvox-aural--make-concrete-plan
           :before
           (list
            (emacsvox-aural--make-concrete-action
             :id 'before :kind 'speech :text "pré"))
           :content
           (emacsvox-aural--make-concrete-content
            :text content-text :speak t)
           :after
           (list
            (emacsvox-aural--make-concrete-action
             :id 'after :kind 'speech :text "Ωmega"))
           :facts (list :content content-text)
           :context '(:icons-enabled nil))))
      (let* ((first-plan (make-plan "日本語abcdef"))
             (second-plan (make-plan "日本語abcdeg")))
        (emacsvox-aural-record-presentation first-plan)
        (emacsvox-aural-record-presentation second-plan)
        (should (= (length emacsvox-aural-presentation-history) 2))
        (let ((second-record (car emacsvox-aural-presentation-history))
              (first-record (cadr emacsvox-aural-presentation-history)))
          (dolist (record (list first-record second-record))
            (should
             (equal
              (emacsvox-aural-presentation-record-payload-preview record)
              "pré日本Ω"))
            (should
             (=
              (string-bytes
               (emacsvox-aural-presentation-record-payload-preview record))
              12))
            (should
             (=
              (emacsvox-aural-presentation-record-payload-character-count
               record)
              17))
            (should
             (=
              (emacsvox-aural-presentation-record-payload-byte-count record)
              25))
            (should
             (emacsvox-aural-presentation-record-payload-truncated-p record))
            (should
             (equal
              (apply
               #'concat
               (emacsvox-aural--history-plan-payload-texts
                (emacsvox-aural-presentation-record-plan record)))
              "pré日本Ω")))
          (should-not
           (equal
            (emacsvox-aural-presentation-record-payload-sha256 first-record)
            (emacsvox-aural-presentation-record-payload-sha256 second-record)))
          (should
           (equal
            (emacsvox-aural-concrete-content-text
             (emacsvox-aural-concrete-plan-content first-plan))
            "日本語abcdef"))
          (should
           (equal
            (emacsvox-aural-concrete-action-text
             (car (emacsvox-aural-concrete-plan-after first-plan)))
            "Ωmega")))))))

(ert-deftest emacsvox-aural-history-refuses-incomplete-preview-replay ()
  "A truncated history preview cannot be announced as complete replay."
  (require 'emacsvox-aural-recent-feedback)
  (let* ((emacsvox-aural--history-preview-max-bytes 4)
         (emacsvox-aural-presentation-history-limit 1)
         (emacsvox-aural-presentation-history nil)
         (plan
          (emacsvox-aural--make-concrete-plan
           :content
           (emacsvox-aural--make-concrete-content
            :text "more than a preview" :speak t)
           :context '(:icons-enabled nil)))
         replayed)
    (emacsvox-aural-record-presentation plan)
    (let ((record (car emacsvox-aural-presentation-history)))
      (cl-letf
          (((symbol-function 'emacsvox-aural-recent-feedback--record)
            (lambda () record))
           ((symbol-function 'emacsvox-aural-preview-play-runs)
            (lambda (&rest _arguments) (setq replayed t)))
           ((symbol-function 'emacsvox-aural-preview-play-concrete-plan)
            (lambda (&rest _arguments) (setq replayed t))))
        (should-error
         (emacsvox-aural-recent-feedback-replay)
         :type 'user-error))
      (should-not replayed))))

(ert-deftest emacsvox-aural-transport-excludes-inhibited-interface-history ()
  "Interface presentations leave existing source history and sequence intact."
  (emacsvox-test--with-transport-scheme
    (let* ((kept 'existing-source-record)
           (emacsvox-aural-presentation-history (list kept))
           (plan
            (emacsvox-aural--make-concrete-plan
             :content
             (emacsvox-aural--make-concrete-content
              :text "Aural row" :speak t)
             :facts '(:role aural-interface)
             :context
             '(:module aural-tools :mode emacsvox-aural-tabulated-mode
               :mode-lineage (emacsvox-aural-tabulated-mode)
               :occasion navigation :history-recording-inhibited t))))
      (should-not (emacsvox-aural-record-presentation plan))
      (should (equal emacsvox-aural-presentation-history (list kept)))
      (should (zerop emacsvox-aural--presentation-sequence)))))

(ert-deftest emacsvox-aural-transport-scales-long-multi-face-document ()
  "Long face-rich text reuses one rule snapshot within bounded resources."
  (emacsvox-test--with-transport-scheme
    (let* ((text (make-string 240 ?x))
           (context (emacsvox-test--transport-context))
           (facts '(:role heading))
           (original
            (symbol-function 'emacsvox-aural--compute-current-rules))
           (computations 0))
      (dotimes (index (length text))
        (put-text-property
         index (1+ index) 'face
         (if (zerop (% index 2)) 'bold 'italic)
         text))
      (clrhash emacsvox-aural--current-rules-cache)
      (setq
       emacsvox-aural--current-rules-cache-hits 0
       emacsvox-aural--current-rules-cache-misses 0)
      (let ((before (memory-use-counts))
            elapsed
            after)
        (cl-letf
            (((symbol-function 'emacsvox-aural--compute-current-rules)
              (lambda (current-context)
                (cl-incf computations)
                (funcall original current-context))))
          (setq
           elapsed
           (car
            (benchmark-run
             1
             (emacsvox-aural-prepare-text text facts context)))))
        (setq after (memory-use-counts))
        (should (= computations 1))
        (should (= emacsvox-aural--current-rules-cache-misses 1))
        (should (> emacsvox-aural--current-rules-cache-hits 100))
        (should (< elapsed 5.0))
        (should (< (- (nth 0 after) (nth 0 before)) 5000000))
        (should (< (- (nth 2 after) (nth 2 before)) 5000000))
        (should (< (- (nth 4 after) (nth 4 before)) 1000000))))))

(ert-deftest emacsvox-aural-transport-compiles-each-source-run-once ()
  "Combined lifetime plans are compiled once for each formatting run."
  (emacsvox-test--with-transport-scheme
    (let* ((text (copy-sequence "abcdef"))
           (context (emacsvox-test--transport-context))
           (original (symbol-function 'emacsvox-aural-compile-plan))
           (compilations 0))
      (add-text-properties 0 2 '(face bold) text)
      (add-text-properties 2 4 '(face italic) text)
      (let ((prepared
             (cl-letf
                 (((symbol-function 'emacsvox-aural-compile-plan)
                   (lambda (&rest arguments)
                     (cl-incf compilations)
                     (apply original arguments))))
               (emacsvox-aural-prepare-text text nil context))))
        (should (= (length (emacsvox-test--concrete-plans-in prepared)) 3))
        (should (= compilations 3))))))

(ert-deftest emacsvox-aural-transport-matches-each-source-run-once ()
  "Run and transition lifetimes share one rule match per formatting run."
  (emacsvox-test--with-transport-scheme
    (let* ((text (copy-sequence "abcdef"))
           (context (emacsvox-test--transport-context))
           (original
            (symbol-function 'emacsvox-aural--matching-rules-for-inputs))
           (matches 0))
      (add-text-properties 0 2 '(face bold) text)
      (add-text-properties 2 4 '(face italic) text)
      (let ((prepared
             (cl-letf
                 (((symbol-function 'emacsvox-aural--matching-rules-for-inputs)
                   (lambda (&rest arguments)
                     (cl-incf matches)
                     (apply original arguments))))
               (emacsvox-aural-prepare-text text nil context))))
        (should (= (length (emacsvox-test--concrete-plans-in prepared)) 3))
        ;; One object-wide match plus one shared run/transition match per run.
        (should (= matches 4))))))

(ert-deftest emacsvox-aural-transport-queue-never-reresolves ()
  "Queueing a compiled plan performs no semantic, resource, or voice lookup."
  (emacsvox-test--with-transport-scheme
    (emacsvox-test--transport-scheme
     '((:id cue
        :match (:role heading)
        :render
        (:before ((:id item :kind cue :cue item))))))
    (let* ((facts '(:role heading))
           (context (emacsvox-test--transport-context))
           (plan
            (emacsvox-aural-compile-plan
             (emacsvox-aural-resolve-active facts context)
             facts context))
           queued)
      (cl-letf (((symbol-function 'emacsvox-aural-resolve-active)
                 (lambda (&rest _) (error "late semantic resolution")))
                ((symbol-function 'emacsvox-aural-resolve-cue)
                 (lambda (&rest _) (error "late resource resolution")))
                ((symbol-function 'tts-get-voice-command)
                 (lambda (&rest _) (error "late voice resolution")))
                ((symbol-function 'emacsvox-queue-resource)
                 (lambda (resource) (setq queued resource))))
        (emacsvox-aural-queue-concrete-plan plan))
      (should (string-suffix-p "/packs/chimes/item.ogg" queued)))))

(ert-deftest emacsvox-aural-transport-prepares-mode-rule-at-source ()
  "A mode rule is concrete before text reaches the scratch buffer."
  (emacsvox-test--with-transport-scheme
    (emacsvox-test--transport-scheme
     '((:id elisp
        :match (:mode emacs-lisp-mode)
        :render (:content (:voice bolden)))))
    (with-temp-buffer
      (setq major-mode 'emacs-lisp-mode)
      (cl-letf (((symbol-function 'tts-get-voice-command)
                 (lambda (voice) (format "<%s>" voice))))
        (let* ((prepared (emacsvox-aural-prepare-text "form"))
               (plan (emacsvox-aural-concrete-plan-at 0 prepared))
               (content
                (emacsvox-aural-concrete-plan-content plan))
               (context
                (emacsvox-aural-concrete-plan-context plan)))
          (should (eq (plist-get context :mode) 'emacs-lisp-mode))
          (should
           (eq
            (plist-get context :source-buffer)
            (current-buffer)))
          (should
           (equal
            (emacsvox-aural-concrete-content-voice-command content)
            (emacsvox-test--transport-adapter-command
             'voice-bolden))))))))

(ert-deftest emacsvox-aural-transport-freezes-layered-face-presentation ()
  "Named faces select composable cues and voice before text is queued."
  (emacsvox-test--with-transport-scheme
    (emacsvox-test--transport-scheme
     '((:id warning-face
        :match
        (:legacy-face font-lock-warning-face :occasion navigation)
        :render
        (:before
         ((:id warning-cue :kind cue :cue warn-user))
         :content (:voice bolden)))))
    (with-temp-buffer
      (cl-letf (((symbol-function 'tts-get-voice-command)
                 (lambda (voice) (format "<%s>" voice))))
        (let* ((text
                (propertize
                 "warning"
                 'face
                 '(font-lock-warning-face bold
                   font-lock-warning-face)))
               (prepared
                (emacsvox-aural-prepare-text
                 text nil
                 (emacsvox-aural-capture-context nil 'navigation)))
               (plan (emacsvox-aural-concrete-plan-at 0 prepared))
               (context (emacsvox-aural-concrete-plan-context plan))
               (content (emacsvox-aural-concrete-plan-content plan)))
          (should
           (equal
            (plist-get context :legacy-faces)
            '(font-lock-warning-face bold)))
          (should (eq (plist-get context :legacy-face-source) 'face))
          (should
           (equal
            (mapcar
             #'emacsvox-aural-concrete-action-cue
             (emacsvox-aural-concrete-plan-before plan))
            '(warn-user)))
          (should
           (equal
            (emacsvox-aural-concrete-content-voice-command content)
            (emacsvox-test--transport-adapter-command
             'voice-bolden))))))))

(ert-deftest emacsvox-aural-transport-normalizes-explicit-face-names ()
  "Symbol, string, list, and anonymous inherited source faces stay named."
  (should
   (equal
    (emacsvox-aural-face-names
     '("font-lock-warning-face"
       (:foreground "red" :inherit font-lock-keyword-face)
       font-lock-warning-face))
    '(font-lock-warning-face font-lock-keyword-face))))

(ert-deftest emacsvox-aural-transport-captures-overlay-face-precedence ()
  "The source snapshot orders overlays before both text face properties."
  (with-temp-buffer
    (insert
     (propertize
      "styled"
      'face "font-lock-keyword-face"
      'font-lock-face '(:inherit font-lock-warning-face)))
    (let ((weaker (make-overlay (point-min) (point-max)))
          (stronger (make-overlay (point-min) (point-max))))
      (overlay-put weaker 'priority 2)
      (overlay-put weaker 'face 'bold)
      (overlay-put stronger 'priority 9)
      (overlay-put stronger 'face "font-lock-comment-face")
      (overlay-put stronger 'font-lock-face 'italic)
      (let* ((snapshot
              (emacsvox-aural-capture-source-faces (point-min)))
             (copy
              (emacsvox-aural-source-substring
               (point-min) (point-max))))
        (should
         (equal
          (mapcar
           (lambda (entry) (plist-get entry :face))
           snapshot)
          '(font-lock-comment-face italic bold
            font-lock-keyword-face font-lock-warning-face)))
        (should
         (equal
          (get-text-property
           0 emacsvox-aural-source-faces-property copy)
          snapshot))
        (should-not
         (get-text-property
          (point-min) emacsvox-aural-source-faces-property))
        (should
         (equal
          (mapcar
           (lambda (entry) (plist-get entry :order))
           snapshot)
          '(0 1 2 3 4)))
        (should
         (equal
          (mapcar
           (lambda (entry)
             (list
              (plist-get entry :source)
              (plist-get entry :property)))
           snapshot)
          '((overlay face)
            (overlay font-lock-face)
            (overlay face)
            (text-property face)
            (text-property font-lock-face))))))))

(ert-deftest emacsvox-aural-source-preserves-effective-overlay-properties ()
  "The frozen source retains overlay invisibility and auditory icons."
  (with-temp-buffer
    (insert "visible secret")
    (setq-local buffer-invisibility-spec t)
    (let ((overlay (make-overlay 9 (point-max))))
      (overlay-put overlay 'priority 7)
      (overlay-put overlay 'invisible t)
      (overlay-put overlay 'auditory-icon 'warn-user)
      (let ((copy
             (emacsvox-aural-source-substring
              (point-min) (point-max))))
        (should (equal copy "visible secret"))
        (should (eq (get-text-property 8 'invisible copy) t))
        (should
         (get-text-property
          8 emacsvox-aural-source-invisible-property copy))
        (should
         (eq (get-text-property 8 'auditory-icon copy) 'warn-user))
        (should-not
         (get-text-property
          9 emacsvox-aural-source-invisible-property))
        (should-not (get-text-property 9 'auditory-icon))))))

(ert-deftest emacsvox-aural-source-coalesces-equal-faces-across-metadata ()
  "Non-speech metadata must not split one continuous source face."
  (with-temp-buffer
    (insert (propertize "edited" 'face 'bold))
    (add-text-properties 1 3 '(help-echo "first metadata run"))
    (add-text-properties 3 5 '(help-echo "second metadata run"))
    (let* ((source
            (emacsvox-aural-source-substring
             (point-min) (point-max)))
           (property emacsvox-aural-source-faces-property))
      (should
       (equal
        (mapcar
         (lambda (record) (plist-get record :face))
         (get-text-property 0 property source))
        '(bold)))
      (should
       (= (next-single-property-change
           0 property source (length source))
          (length source))))))

(ert-deftest emacsvox-aural-source-freezes-effective-invisibility-decision ()
  "TTS removes source-hidden text despite a different destination spec."
  (let (copy)
    (with-temp-buffer
      (insert "visible secret")
      (setq-local buffer-invisibility-spec '((fold . t)))
      (let ((overlay (make-overlay 9 (point-max))))
        (overlay-put overlay 'invisible 'fold)
        (setq
         copy
         (emacsvox-aural-source-substring
          (point-min) (point-max)))))
    (with-temp-buffer
      (setq-local buffer-invisibility-spec nil)
      (insert copy)
      (tts--delete-invisible-text)
      (should (equal (buffer-string) "visible ")))))

(ert-deftest emacsvox-aural-native-visibility-snapshot-outlives-source ()
  "Captured visible and hidden states survive source death and another buffer."
  (emacsvox-test--with-transport-scheme
    (dolist (source-hidden '(nil t))
      (let (text context)
        (with-temp-buffer
          (insert "visible text")
          (setq-local buffer-invisibility-spec (and source-hidden '((fold . t))))
          (overlay-put (make-overlay 9 (point-max)) 'invisible 'fold)
          (setq text (emacsvox-aural-source-substring (point-min) (point-max))
                context (emacsvox-aural-capture-context)))
        (dolist (destination-hidden '(nil t))
          (with-temp-buffer
            (setq-local buffer-invisibility-spec (and destination-hidden '((fold . t))))
            (let* ((result (emacsvox-test--capture-native-timeline text :context context))
                   (spans (plist-get (plist-get result :timeline) :spans)))
              (should (equal (string-trim
                              (mapconcat (lambda (span) (plist-get span :text)) spans ""))
                             (if source-hidden "visible" "visible text"))))))))))

(ert-deftest emacsvox-aural-native-mixed-captured-and-raw-visibility ()
  "Snapshot boundaries remain distinct from raw strings with the same category."
  (emacsvox-test--with-transport-scheme
    (let (captured)
      (with-temp-buffer
        (setq-local buffer-invisibility-spec nil)
        (insert (propertize "captured" 'invisible 'fold))
        (setq captured (emacsvox-aural-source-substring (point-min) (point-max))))
      (with-temp-buffer
        (setq-local buffer-invisibility-spec '((fold . t)))
        (let ((raw (propertize "raw" 'invisible 'fold)))
          (dolist (text (list (concat raw captured) (concat captured raw)))
            (let* ((result (emacsvox-test--capture-native-timeline text))
                   (spans (plist-get (plist-get result :timeline) :spans)))
              (should (equal (string-trim
                              (mapconcat (lambda (span) (plist-get span :text)) spans ""))
                             "captured")))))))))

(ert-deftest emacsvox-aural-source-keeps-source-visible-property-visible ()
  "An inactive source invisibility value is not treated as hidden later."
  (let (copy)
    (with-temp-buffer
      (insert "visible text")
      (setq-local buffer-invisibility-spec nil)
      (let ((overlay (make-overlay 9 (point-max))))
        (overlay-put overlay 'invisible 'fold)
        (setq
         copy
         (emacsvox-aural-source-substring
          (point-min) (point-max)))))
    (should (eq (get-text-property 8 'invisible copy) 'fold))
    (should-not
     (get-text-property
      8 emacsvox-aural-source-invisible-property copy))
    (with-temp-buffer
      (setq-local buffer-invisibility-spec nil)
      (insert copy)
      (tts--delete-invisible-text)
      (should (equal (buffer-string) "visible text")))))

(ert-deftest emacsvox-aural-source-captures-effective-overlay-icon ()
  "The strongest overlay icon replaces a copied text-property icon."
  (with-temp-buffer
    (insert (propertize "item" 'auditory-icon 'item))
    (let ((weak (make-overlay (point-min) (point-max)))
          (strong (make-overlay (point-min) (point-max))))
      (overlay-put weak 'priority 2)
      (overlay-put weak 'auditory-icon 'button)
      (overlay-put strong 'priority 9)
      (overlay-put strong 'auditory-icon 'warn-user)
      (let ((copy
             (emacsvox-aural-source-substring
              (point-min) (point-max))))
        (should
         (eq (get-text-property 0 'auditory-icon copy) 'warn-user))
        (should
         (eq (get-text-property (point-min) 'auditory-icon) 'item))))))

(ert-deftest emacsvox-aural-transport-source-and-frozen-faces-agree ()
  "Frozen speech uses the same overlay snapshot captured at its source."
  (emacsvox-test--with-transport-scheme
    (emacsvox-test--transport-scheme
     '((:id warning-overlay
        :match (:legacy-face font-lock-warning-face)
        :render
        (:before
         ((:id warning-overlay-cue :kind cue :cue warn-user))))))
    (with-temp-buffer
      (insert "warning")
      (let ((overlay (make-overlay (point-min) (point-max))))
        (overlay-put overlay 'priority '(nil . 7))
        (overlay-put overlay 'face "font-lock-warning-face")
        (let* ((snapshot
                (emacsvox-aural-capture-source-faces (point-min)))
               (source
                (emacsvox-aural-source-substring
                 (point-min) (point-max)))
               (prepared
                (emacsvox-aural-prepare-text source))
               (plan
                (emacsvox-aural-concrete-plan-at 0 prepared))
               (context
                (emacsvox-aural-concrete-plan-context plan)))
          (should
           (equal
            (plist-get context :legacy-faces)
            '(font-lock-warning-face)))
          (should
           (eq
            (plist-get context :legacy-face-source)
            'overlay-face))
          (should
           (equal
            (plist-get context :legacy-face-provenance)
            snapshot))
          (should
           (equal
            (mapcar
             #'emacsvox-aural-concrete-action-cue
             (emacsvox-aural-concrete-plan-before plan))
            '(warn-user))))))))

(ert-deftest emacsvox-aural-transport-detects-partially-prepared-text ()
  "A raw suffix prevents a mixed string from bypassing source preparation."
  (emacsvox-test--with-transport-scheme
    (let* ((prepared (emacsvox-aural-prepare-text "prepared"))
           (mixed (concat prepared " raw")))
      (should (emacsvox-aural-prepared-text-p prepared))
      (should-not (emacsvox-aural-prepared-text-p mixed)))))

(ert-deftest emacsvox-aural-transport-preserves-voice-lock-compatibility ()
  "Legacy personalities compile only when legacy voice locking is enabled."
  (emacsvox-test--with-transport-scheme
    (let ((text (propertize "styled" 'personality 'voice-bolden)))
      (cl-letf (((symbol-function 'tts-get-voice-command)
                 (lambda (voice) (format "<%s>" voice))))
        (let* ((voice-lock-mode t)
               (prepared (emacsvox-aural-prepare-text text))
               (content
                (emacsvox-aural-concrete-plan-content
                 (emacsvox-aural-concrete-plan-at 0 prepared))))
          (should
           (equal
            (emacsvox-aural-concrete-content-voice-command content)
            (emacsvox-test--transport-adapter-command 'voice-bolden))))
        (let* ((voice-lock-mode nil)
               (prepared (emacsvox-aural-prepare-text text))
               (content
                (emacsvox-aural-concrete-plan-content
                 (emacsvox-aural-concrete-plan-at 0 prepared))))
          (should-not
           (emacsvox-aural-concrete-content-voice-command content)))))))

(ert-deftest emacsvox-aural-transport-coalesces-equivalent-midword-runs ()
  "Equivalent formatting runs do not split one word at the speech server."
  (emacsvox-test--with-transport-scheme
    (let* ((text
            (concat
             (propertize "N" 'face 'bold)
             "etwork"))
           (context
            '(:module core
              :mode text-mode
              :mode-lineage (text-mode)
              :occasion continuous
              :face-presentation-enabled t
              :voice-lock-enabled nil))
           (prepared
            (emacsvox-aural-prepare-text text nil context))
           events)
      (with-temp-buffer
        (insert prepared)
        (cl-letf
            (((symbol-function 'tts-voice-reset-code)
              (lambda () "RESET"))
             ((symbol-function 'tts--protocol-queue-code)
              (lambda (code) (push (list 'code code) events)))
             ((symbol-function 'tts--protocol-queue-text)
              (lambda (payload) (push (list 'text payload) events))))
          (tts-audio-format (point-min) (point-max))))
      (should
       (equal
        (nreverse events)
        '((code "RESET")
          (text "Network"))))
      (should (= (length emacsvox-aural-presentation-history) 2)))))

(ert-deftest emacsvox-aural-transport-keeps-real-midword-voice-boundaries ()
  "A genuine voice change remains separate at the speech server."
  (emacsvox-test--with-transport-scheme
    (let* ((text
            (concat
             (propertize "N" 'personality 'voice-bolden)
             "etwork"))
           (context
            '(:module core
              :mode text-mode
              :mode-lineage (text-mode)
              :occasion continuous
              :face-presentation-enabled t
              :voice-lock-enabled t))
           prepared
           events)
      (cl-letf
          (((symbol-function 'tts-get-voice-command)
            (lambda (voice) (format "<%s>" voice))))
        (setq prepared
              (emacsvox-aural-prepare-text text nil context)))
      (with-temp-buffer
        (insert prepared)
        (cl-letf
            (((symbol-function 'tts-voice-reset-code)
              (lambda () "RESET"))
             ((symbol-function 'tts--protocol-queue-code)
              (lambda (code) (push (list 'code code) events)))
             ((symbol-function 'tts--protocol-queue-text)
              (lambda (payload) (push (list 'text payload) events))))
          (tts-audio-format (point-min) (point-max))))
      (should
       (equal
        (mapcar #'cadr
                (seq-filter
                 (lambda (event) (eq (car event) 'text))
                 (nreverse events)))
        '("N" "etwork"))))))

(ert-deftest emacsvox-aural-transport-face-rules-ignore-voice-lock ()
  "The face-rule toggle and legacy Voice Lock remain independent at source."
  (emacsvox-test--with-transport-scheme
    (emacsvox-test--transport-scheme
     '((:id warning-face
        :match (:legacy-face font-lock-warning-face)
        :render
        (:before
         ((:id warning-cue :kind cue :cue warn-user))
         :content (:voice bolden)))))
    (cl-letf (((symbol-function 'tts-get-voice-command)
               (lambda (voice) (format "<%s>" voice))))
      (dolist
          (case
           '((t t t voice-bolden)
             (t nil t voice-bolden)
             (nil t nil voice-lighten)
             (nil nil nil nil)))
        (pcase-let
            ((`(,faces ,voice-lock ,expected-cue ,expected-voice) case))
          (let* ((emacsvox-aural-face-presentation-enabled faces)
                 (voice-lock-mode voice-lock)
                 (text
                  (propertize
                   "warning"
                   'face 'font-lock-warning-face
                   'personality 'voice-lighten))
                 (prepared (emacsvox-aural-prepare-text text))
                 (plan (emacsvox-aural-concrete-plan-at 0 prepared))
                 (context (emacsvox-aural-concrete-plan-context plan))
                 (voice-command
                  (emacsvox-aural-concrete-content-voice-command
                   (emacsvox-aural-concrete-plan-content plan))))
            (should
             (eq
              (plist-get context :face-presentation-enabled)
              faces))
            (should
             (eq (plist-get context :voice-lock-enabled) voice-lock))
            (should
             (eq
               (not
               (null
                (emacsvox-aural-concrete-plan-before plan)))
              expected-cue))
            (if expected-voice
                (should
                 (equal
                  voice-command
                  (emacsvox-test--transport-adapter-command
                   expected-voice)))
              (should-not voice-command))))))))

(ert-deftest emacsvox-aural-transport-inaudible-overrides-face-rule-voice ()
  "Compatibility inaudibility remains authoritative over a face-rule voice."
  (emacsvox-test--with-transport-scheme
    (emacsvox-test--transport-scheme
     '((:id warning-face
        :match (:legacy-face font-lock-warning-face)
        :render
        (:before
         ((:id warning-cue :kind cue :cue warn-user))
         :content (:voice bolden)))))
    (let* ((voice-lock-mode t)
           (text
            (propertize
             "warning"
             'face 'font-lock-warning-face
             'personality 'inaudible))
           (prepared (emacsvox-aural-prepare-text text))
           (plan (emacsvox-aural-concrete-plan-at 0 prepared))
           (content (emacsvox-aural-concrete-plan-content plan)))
      (should-not (emacsvox-aural-concrete-content-speak content))
      (should-not
       (emacsvox-aural-concrete-content-voice-command content))
      (should
       (equal
        (mapcar
         #'emacsvox-aural-concrete-action-cue
         (emacsvox-aural-concrete-plan-before plan))
        '(warn-user))))))

(ert-deftest emacsvox-aural-transport-freezes-local-suppression-at-source ()
  "Face and personality suppression become frozen source presentation policy."
  (emacsvox-test--with-transport-scheme
    (emacsvox-test--transport-scheme
     '((:id warning-face
        :match (:legacy-face font-lock-warning-face)
        :render (:content (:voice bolden)))))
    (let ((voice-lock-mode t)
          (voice-setup-face-voice-table (make-hash-table :test #'eq)))
      (puthash
       'font-lock-warning-face 'voice-lighten
       voice-setup-face-voice-table)
      (dolist
          (text
           (list
            (propertize
             "face" 'face 'font-lock-warning-face)
            (propertize
             "personality" 'personality 'voice-lighten)))
        (with-temp-buffer
          (insert text)
          (goto-char (point-min))
          (cl-letf (((symbol-function 'emacsvox-icon) #'ignore))
            (voice-setup-toggle-silence-personality))
          (let* ((source
                  (emacsvox-aural-source-substring
                   (point-min) (point-max)))
                 (prepared (emacsvox-aural-prepare-text source))
                 (plan (emacsvox-aural-concrete-plan-at 0 prepared)))
            (should
             (eq
              (plist-get
               (emacsvox-aural-concrete-plan-context plan)
               :legacy-personality)
              'inaudible))
            (should-not
             (emacsvox-aural-concrete-content-speak
              (emacsvox-aural-concrete-plan-content plan)))))))))

(ert-deftest emacsvox-aural-transport-tts-speak-control-matrix ()
  "The three presentation controls remain independent through real TTS."
  (emacsvox-test--with-transport-scheme
    (emacsvox-test--transport-scheme
     '((:id warning-face
        :match (:legacy-face font-lock-warning-face)
        :render
        (:before
         ((:id warning-cue :kind cue :cue warn-user))
         :content (:voice bolden)))))
    (let ((text
           (propertize
            "warning"
            'face 'font-lock-warning-face
            'personality 'voice-lighten
            'auditory-icon 'item)))
      (dolist
          (case
           '((t t t (item warn-user) voice-bolden)
             (t t nil (item warn-user) voice-bolden)
             (t nil t (item warn-user) voice-bolden)
             (t nil nil (item warn-user) voice-bolden)
             (nil t t (item) voice-lighten)
             (nil t nil (item) voice-lighten)
             (nil nil t (item) nil)
             (nil nil nil (item) nil)))
        (pcase-let
            ((`(,faces ,voice-lock ,icons ,cues ,voice) case))
          (let* ((result
                  (emacsvox-test--tts-source-policy-result
                   text faces voice-lock icons icons))
                 (context (plist-get result :context))
                 (resources (plist-get result :resources)))
            (should
             (eq
              (plist-get context :face-presentation-enabled)
              faces))
            (should
             (eq (plist-get context :voice-lock-enabled) voice-lock))
            (should (eq (plist-get context :icons-enabled) icons))
            (should (equal (plist-get result :cues) cues))
            (if voice
                (should
                 (equal
                  (plist-get result :voice-command)
                  (emacsvox-test--transport-adapter-command voice)))
              (should-not (plist-get result :voice-command)))
            (should
             (= (length resources)
                (if icons (length cues) 0)))))))))

(ert-deftest emacsvox-aural-transport-tts-speak-keeps-source-icon-policy ()
  "Scratch-buffer formatting honors the frozen source-local icon policy."
  (emacsvox-test--with-transport-scheme
    (let* ((text (propertize "item" 'auditory-icon 'item))
           (source-off
            (emacsvox-test--tts-source-policy-result
             text nil nil nil t))
           (source-on
            (emacsvox-test--tts-source-policy-result
             text nil nil t nil)))
      (should (equal (plist-get source-off :cues) '(item)))
      (should-not
       (plist-get
        (plist-get source-off :context)
        :icons-enabled))
      (should-not (plist-get source-off :resources))
      (should (equal (plist-get source-on :cues) '(item)))
      (should
       (plist-get
        (plist-get source-on :context)
        :icons-enabled))
      (should (= (length (plist-get source-on :resources)) 1)))))

(ert-deftest emacsvox-aural-transport-tts-speak-keeps-source-snapshot ()
  "Scratch-buffer formatting receives a plan resolved in the source mode."
  (emacsvox-test--with-transport-scheme
    (emacsvox-test--transport-scheme
     '((:id source-mode
        :match (:mode emacs-lisp-mode)
        :render (:content (:voice bolden)))))
    (when-let* ((scratch (get-buffer " *tts-scratch-buffer* ")))
      (kill-buffer scratch))
    (let ((tts-speaker-process 'speaker)
          (tts-stop-immediately nil)
          (tts-quiet nil)
          (emacsvox-pronounce-table nil)
          (emacsvox-pronounce-personality nil)
          captured)
      (unwind-protect
          (with-temp-buffer
            (setq major-mode 'emacs-lisp-mode)
            (cl-letf
                (((symbol-function 'process-live-p) (lambda (_) t))
                 ((symbol-function 'tts-get-voice-command)
                  (lambda (voice) (format "<%s>" voice)))
                 ((symbol-function 'tts--protocol-sync) #'ignore)
                 ((symbol-function 'tts--protocol-dispatch) #'ignore)
                 ((symbol-function 'tts-audio-format)
                  (lambda (start _end)
                    (let ((plan
                           (emacsvox-aural-concrete-plan-at start)))
                      (setq
                       captured
                       (list
                        major-mode
                        (plist-get
                         (emacsvox-aural-concrete-plan-context plan)
                         :mode)
                        (emacsvox-aural-concrete-content-voice-command
                         (emacsvox-aural-concrete-plan-content plan)))))))
                 ((symbol-function 'tts-move-across-a-chunk)
                  (lambda (&rest _)
                    (goto-char (point-max))
                    t)))
              (tts-speak "form")))
        (when-let* ((scratch (get-buffer " *tts-scratch-buffer* ")))
          (kill-buffer scratch)))
      (should
       (equal
        captured
        `(fundamental-mode
          emacs-lisp-mode
          ,(emacsvox-test--transport-adapter-command
            'voice-bolden)))))))

(ert-deftest emacsvox-aural-transport-cleanup-preserves-frozen-plan ()
  "Scratch-buffer replacements retain the plan frozen at submission."
  (let ((plan (list :frozen-plan t))
        (positioned (list :positioned-actions t))
        (property emacsvox-aural-concrete-plan-property)
        (positioned-property
         emacsvox-aural-concrete-positioned-actions-property)
        (emacsvox-pronounce-personality nil))
    (dolist
        (case
         (list
          (cons
           "[x]"
           (lambda () (tts-fix-brackets 'all)))
          (cons
           "xxxx"
           (lambda ()
             (let ((tts-cleanup-repeats '("x")))
               (tts-handle-repeating-patterns 'all))))
          (cons
           "word"
           (lambda ()
             (let ((table (make-hash-table :test #'equal)))
               (puthash "word" "replacement" table)
               (tts-apply-pronunciations table))))))
      (with-temp-buffer
        (insert
         (propertize
          (car case) property plan positioned-property positioned))
        (funcall (cdr case))
        (should
         (not
          (text-property-not-all
           (point-min) (point-max) property plan)))
        (should
         (not
          (text-property-not-all
           (point-min) (point-max) positioned-property positioned)))))))

(ert-deftest emacsvox-aural-transport-capitalization-compiles-at-source ()
  "Capitalization actions compile at the boundary without changing text."
  (emacsvox-test--with-transport-scheme
    (emacsvox-test--transport-scheme
     '((:id source-mode
        :match (:role heading :mode emacs-lisp-mode)
        :render (:content (:voice bolden)))))
    (let ((tts-caps t)
          (emacsvox-capitalization-presentation 'spoken)
          (emacsvox-aural-submission-facts
           '(:role heading :content "Word"))
          prepared)
      (with-temp-buffer
        (setq major-mode 'emacs-lisp-mode)
        (cl-letf
            (((symbol-function 'tts-get-voice-command)
              (lambda (voice) (format "<%s>" voice))))
          (setq
           prepared
           (emacsvox-aural-prepare-text
            "Word"
            emacsvox-aural-submission-facts
            '(:mode emacs-lisp-mode :occasion continuous
              :voice-lock-enabled t)))))
      (should (equal (substring-no-properties prepared) "Word"))
      (let* ((plan
              (get-text-property
               0 emacsvox-aural-concrete-plan-property prepared))
             (action
              (car (emacsvox-aural-concrete-plan-before plan))))
        (should (eq (emacsvox-aural-concrete-action-kind action) 'speech))
        (should (equal (emacsvox-aural-concrete-action-text action) "cap"))
        (should
         (equal
          (emacsvox-aural-concrete-content-voice-command
           (emacsvox-aural-concrete-plan-content plan))
          (emacsvox-test--transport-adapter-command 'voice-bolden)))))))

(ert-deftest emacsvox-aural-transport-indentation-compiles-at-source ()
  "Line indentation facts freeze a rising tone without changing source text."
  (emacsvox-test--with-transport-scheme
   (emacsvox-test--transport-scheme nil)
   (dolist (timing '(overlay insert))
     (let ((emacsvox-indentation-tone-timing timing)
           (emacsvox-audio-indentation t)
           (emacsvox-indentation-presentation 'pitch-tone)
           (emacsvox-indentation-pitch-tone-base 250.0)
           (emacsvox-indentation-pitch-tone-semitones-per-column 1.0)
           (emacsvox-indentation-pitch-tone-maximum 2000.0)
           (emacsvox-indentation-pitch-tone-duration 10)
           (emacsvox-show-point nil)
           (tts-punctuation-mode 'all)
           line
           prepared)
       (with-temp-buffer
         (insert "    value")
         (goto-char (point-min))
         (emacsvox-speak-line-with-speaker
          (lambda (text) (setq line text)))
         ;; Capture timing before changing the buffer preference.
         (setq emacsvox-indentation-tone-timing
               (if (eq timing 'overlay) 'insert 'overlay))
         (setq
          prepared
          (emacsvox-aural-prepare-text
           line nil
           '(:mode text-mode :occasion navigation
                   :voice-lock-enabled t))))
       (should (equal (substring-no-properties prepared) "    value"))
       (should
        (eq
         (get-text-property
          4 emacsvox-aural-concrete-plan-property prepared)
         (get-text-property
          5 emacsvox-aural-concrete-plan-property prepared)))
       (let* ((plan
               (get-text-property
                4 emacsvox-aural-concrete-plan-property prepared))
              (action
               (car (emacsvox-aural-concrete-plan-before plan)))
              (built
               (emacsvox-aural--build-structured-timeline
                1 1 (list (list plan "value" nil))))
              (envelope (car built))
              (span (aref (plist-get envelope :spans) 0))
              (wire-tone
               (seq-find
                (lambda (entry)
                  (equal (plist-get entry :type) "tone"))
                (append (plist-get envelope :actions) nil))))
         (should (eq (emacsvox-aural-concrete-action-kind action) 'tone))
         (should
          (eq (emacsvox-aural-concrete-action-audio-mode action) timing))
         (should
          (>
           (emacsvox-aural-concrete-action-pitch action)
           emacsvox-indentation-pitch-tone-base))
         (should
          (>=
           (emacsvox-aural-concrete-action-duration action)
           (emacsvox-speak--blank-line-tone-duration)))
         (should (equal (plist-get span :text) "value"))
         (should (equal (plist-get wire-tone :mode) (symbol-name timing))))))))

(ert-deftest emacsvox-aural-transport-indentation-presents-once-across-runs ()
  "Indentation presents once inside a whole-line, multi-face object."
  (emacsvox-test--with-transport-scheme
   (emacsvox-test--transport-scheme nil)
   (dolist (timing '(overlay insert))
     (dolist
         (case
          '((spoken (speech))
            (duration-tone (tone))
            (pitch-tone (tone))
            (spoken-duration-tone (speech tone))
            (spoken-pitch-tone (speech tone))))
       (let* ((presentation (car case))
              (line (copy-sequence "        self.hash = hash"))
              prepared
              leading-plan
              plans)
         (add-text-properties
          0 (length line)
          (list emacsvox-aural-object-property 'native-line)
          line)
         (add-text-properties 8 12 '(face font-lock-keyword-face) line)
         (add-text-properties 13 17 '(face font-lock-variable-name-face) line)
         (emacsvox-speak--annotate-indentation
          line
          (list
           :events '(indentation-located)
           :indentation-columns 8
           :indentation-presentation presentation
           :indentation-tone-timing timing
           :indentation-tone-pitch 500.0
           :indentation-tone-duration 150))
         (setq
          prepared
          (emacsvox-aural-prepare-text
           line nil
           '(:mode python-mode :occasion navigation
                   :voice-lock-enabled nil)))
         (setq
          leading-plan
          (get-text-property
           0 emacsvox-aural-concrete-plan-property prepared))
         (setq
          plans
          (mapcar
           (lambda (position)
             (get-text-property
              position emacsvox-aural-concrete-plan-property prepared))
           '(8 12 13)))
         (should (not (eq (nth 0 plans) (nth 1 plans))))
         (should (not (eq (nth 1 plans) (nth 2 plans))))
         (should-not (emacsvox-aural-concrete-plan-before leading-plan))
         (should
          (equal
           (substring-no-properties prepared)
           "        self.hash = hash"))
         (should (eq (get-text-property 8 'face prepared)
                     'font-lock-keyword-face))
         (should (eq (get-text-property 13 'face prepared)
                     'font-lock-variable-name-face))
         (should
          (equal
           (mapcar
            #'emacsvox-aural-concrete-action-kind
            (emacsvox-aural-concrete-plan-before (car plans)))
           (cadr case)))
         (let* ((built
                 (emacsvox-aural--build-structured-timeline
                  1 1 (cl-mapcar #'list plans '("self" "." "hash") '(nil nil nil))))
                (tones
                 (seq-filter
                  (lambda (action) (equal (plist-get action :type) "tone"))
                  (append (plist-get (car built) :actions) nil))))
           (should (= (length tones) (if (eq presentation 'spoken) 0 1)))
           (when tones
             (should (equal (plist-get (car tones) :mode) (symbol-name timing)))))
         (dolist (plan (cdr plans))
           (should-not (emacsvox-aural-concrete-plan-before plan))))))))

(ert-deftest emacsvox-aural-transport-notification-captures-before-logging ()
  "Notification logging cannot replace the source buffer context."
  (let ((destination (generate-new-buffer " *notification-log*"))
        captured)
    (unwind-protect
        (with-temp-buffer
          (setq major-mode 'emacs-lisp-mode)
          (let ((source (current-buffer))
                (tts-notify-process nil)
                (tts-speaker-process nil))
            (cl-letf
                (((symbol-function 'emacsvox-log-notification)
                  (lambda (_text) (set-buffer destination)))
                 ((symbol-function 'tts-speak)
                  (lambda (_text)
                    (setq
                     captured
                     (copy-tree
                      emacsvox-aural-submission-context)))))
              (tts-notify "ready"))
            (should
             (eq (plist-get captured :source-buffer) source))
            (should
             (eq (plist-get captured :mode) 'emacs-lisp-mode))
            (should
             (eq (plist-get captured :occasion) 'notification))))
      (kill-buffer destination))))

(ert-deftest emacsvox-aural-native-notification-captures-before-logging ()
  "Atomic notification logging cannot replace the source buffer context."
  (let ((destination (generate-new-buffer " *native-notification-log*"))
        captured)
    (unwind-protect
        (with-temp-buffer
          (setq major-mode 'emacs-lisp-mode)
          (let ((source (current-buffer)))
            (cl-letf
                (((symbol-function 'emacsvox-log-notification)
                  (lambda (_text) (set-buffer destination)))
                 ((symbol-function 'emacsvox-aural-submit)
                  (lambda (_text &rest arguments)
                    (setq captured (copy-tree (plist-get arguments :context))))))
              (emacsvox-aural-submit-notification "ready"))
            (should (eq (plist-get captured :source-buffer) source))
            (should (eq (plist-get captured :mode) 'emacs-lisp-mode))
            (should (eq (plist-get captured :occasion) 'notification))))
      (kill-buffer destination))))

(ert-deftest emacsvox-aural-transport-immediate-icon-uses-concrete-cue ()
  "A one-cue compatibility plan uses the selected local concrete adapter."
  (emacsvox-test--with-transport-scheme
    (let ((emacsvox-use-icons t)
          played)
      (cl-letf
          (((symbol-function 'emacsvox-sounds-play-concrete-cue)
            (lambda (resource sample-id)
              (setq played (list resource sample-id)))))
        (emacsvox-icon 'item))
      (should (string-suffix-p "/packs/chimes/item.ogg" (car played)))
      (should
       (string-prefix-p
        "emacsvox-chimes-item-" (cadr played))))))

(ert-deftest emacsvox-aural-transport-direct-icon-inherits-submission-facts ()
  "A compatibility icon keeps semantic facts, module, and occasion in scope."
  (emacsvox-test--with-transport-scheme
    (let ((emacsvox-use-icons t)
          (emacsvox-aural-submission-facts
           '(:events (focus-entered)))
          (emacsvox-aural-submission-module 'python)
          (emacsvox-aural-submission-occasion 'navigation)
          played
          plan)
      (cl-letf
          (((symbol-function 'emacsvox-sounds-play-concrete-cue)
            (lambda (resource sample-id)
              (setq played (list resource sample-id)))))
        (setq plan (emacsvox-icon 'paragraph)))
      (should played)
      (should
       (equal
        (plist-get
         (emacsvox-aural-concrete-plan-facts plan)
         :events)
        '(focus-entered)))
      (should
       (eq
        (plist-get
         (emacsvox-aural-concrete-plan-context plan)
         :module)
        'python))
      (should
       (eq
        (plist-get
         (emacsvox-aural-concrete-plan-context plan)
         :occasion)
        'navigation)))))

(ert-deftest emacsvox-aural-transport-rich-icon-plan-uses-server-queue ()
  "A spoken replacement is queued whether or not cue audio is enabled."
  (emacsvox-test--with-transport-scheme
    (setq
     emacsvox-aural-user-rules
     '((:id speak-item
        :match (:legacy-cue item)
        :render
        (:before
         (:remove (legacy-cue)
          :append
          ((:id spoken-item :kind speech :text "item")))))))
    (dolist (icons-enabled '(t nil))
      (let ((tts-speaker-process 'speaker)
            (emacsvox-use-icons icons-enabled)
            events)
        (cl-letf
            (((symbol-function 'process-live-p) (lambda (_) t))
             ((symbol-function 'emacsvox-sounds-play-concrete-cue)
              (lambda (&rest _) (push 'local events)))
             ((symbol-function 'tts--protocol-queue-text)
              (lambda (text) (push (list 'text text) events)))
             ((symbol-function 'tts--protocol-dispatch)
              (lambda () (push 'dispatch events))))
          (emacsvox-icon 'item))
        (should
         (equal
          (nreverse events)
          '((text "item") dispatch)))))))

(ert-deftest emacsvox-aural-transport-unknown-icon-falls-back-concretely ()
  "An unknown legacy cue is compiled to the concrete button fallback."
  (emacsvox-test--with-transport-scheme
    (let* ((context (emacsvox-test--transport-context))
           (plan
            (emacsvox-aural-compile-plan
             (emacsvox-aural-resolve-legacy-icon
              'not-registered context)
             nil context))
           (cue (car (emacsvox-aural-concrete-plan-before plan))))
      (should (eq (emacsvox-aural-concrete-action-cue cue) 'button))
      (should
       (string-suffix-p
        "/packs/chimes/button.ogg"
        (emacsvox-aural-concrete-action-resource cue)))
      (should (emacsvox-aural-concrete-plan-degradations plan)))))

(ert-deftest emacsvox-aural-transport-pulse-waits-for-real-upload-status ()
  "Exercise the actual subprocess return path before requesting playback."
  (let* ((success (executable-find "true"))
         (failure (executable-find "false"))
         (emacsvox-pactl success)
         (emacsvox-play-program success)
         (emacsvox-sounds-owned-samples (make-hash-table :test #'equal))
         (id "owned-one"))
    (skip-unless (and success failure))
    ;; A detached call-process returns nil even for a successful process.
    (let ((player (emacsvox-sounds-play-concrete-cue "one.ogg" id)))
      (should (processp player))
      (should (equal (gethash id emacsvox-sounds-owned-samples) "one.ogg")))
    (let ((emacsvox-pactl failure))
      (should (equal id (emacsvox-sounds-ensure-sample "one.ogg" id)))
      (should-error (emacsvox-sounds-ensure-sample "two.ogg" id)
                    :type 'emacsvox-sounds--sample-error)
      (should-not (gethash id emacsvox-sounds-owned-samples)))
    (should (equal id (emacsvox-sounds-ensure-sample "two.ogg" id)))
    (should (equal (gethash id emacsvox-sounds-owned-samples) "two.ogg"))))

(ert-deftest emacsvox-aural-transport-pulse-forgets-a-lost-sample ()
  "Retry on a later request after the player loses a cached sample."
  (let* ((failure (executable-find "false"))
         (success (executable-find "true"))
         (emacsvox-sounds-owned-samples (make-hash-table :test #'equal))
         (resource "one.ogg")
         (id "owned-one"))
    (skip-unless (and success failure))
    (let ((emacsvox-pactl success))
      (emacsvox-sounds-ensure-sample resource id))
    (let* ((emacsvox-pactl failure)
           (emacsvox-play-program failure)
           (player (emacsvox-sounds-play-concrete-cue resource id)))
      (while (accept-process-output player 1))
      (should (eq (process-status player) 'exit))
      (should-not (zerop (process-exit-status player)))
      (should-not (gethash id emacsvox-sounds-owned-samples)))
    (let* ((emacsvox-pactl success)
           (emacsvox-play-program success)
           (player (emacsvox-sounds-play-concrete-cue resource id)))
      (while (accept-process-output player 1))
      (should (zerop (process-exit-status player)))
      (should (equal (gethash id emacsvox-sounds-owned-samples) resource)))))

(ert-deftest emacsvox-aural-transport-pulse-failure-keeps-commands-running ()
  "An unavailable local cue neither stops a command nor reports success."
  (emacsvox-test--with-transport-scheme
    (let* ((failure (executable-find "false"))
           (success (executable-find "true"))
           (missing (make-temp-name
                     (expand-file-name "no-player-" temporary-file-directory)))
           (emacsvox-use-icons t)
           (emacsvox-sounds-owned-samples (make-hash-table :test #'equal))
           (emacsvox-aural-diagnostic-log-file
            (and success failure (make-temp-file "cue-log-")))
           (emacsvox-aural-plan-presented-hook
            (list (lambda (_) (ert-fail "Announced a failed cue")))))
      (skip-unless (and success failure))
      (unwind-protect
          (progn
            (dolist (player (list failure missing))
              (let ((emacsvox-pactl player)
                    (emacsvox-play-program player))
                (emacsvox-icon 'time)
                (should-not emacsvox-aural-presentation-history)
                (should (zerop (hash-table-count emacsvox-sounds-owned-samples)))))
            (with-temp-buffer
              (insert-file-contents emacsvox-aural-diagnostic-log-file)
              (should (= 2 (how-many ":event cue-playback-error")))
              (should-not (search-forward missing nil t)))
            ;; Reattempt the same cue after recovery.
            (let ((emacsvox-pactl success)
                  (emacsvox-play-program success)
                  (emacsvox-aural-plan-presented-hook nil))
              (emacsvox-icon 'time)
              (should (= 1 (length emacsvox-aural-presentation-history)))
              (should (= 1 (hash-table-count emacsvox-sounds-owned-samples)))))
        (delete-file emacsvox-aural-diagnostic-log-file)))))

(ert-deftest emacsvox-aural-transport-owns-and-releases-pulse-samples ()
  "Only successful Emacsvox uploads are cached and later unloaded."
  (let ((emacsvox-pactl "/usr/bin/pactl")
        (emacsvox-sounds-owned-samples
         (make-hash-table :test #'equal))
        calls)
    (cl-letf (((symbol-function 'call-process)
               (lambda (_program _in _destination _display &rest args)
                 (push args calls)
                 0)))
      (emacsvox-sounds-ensure-sample "/sounds/one.ogg" "owned-one")
      (emacsvox-sounds-ensure-sample "/sounds/one.ogg" "owned-one")
      (emacsvox-sounds-ensure-sample "/sounds/two.ogg" "owned-two")
      (emacsvox-sounds-ensure-sample "/sounds/new.ogg" "owned-one")
      (emacsvox-sounds-release-samples '("owned-two"))
      (should-not
       (gethash "owned-one" emacsvox-sounds-owned-samples))
      (should
       (equal
        (gethash "owned-two" emacsvox-sounds-owned-samples)
        "/sounds/two.ogg"))
      (should
       (equal
        (nreverse calls)
        '(("upload-sample" "/sounds/one.ogg" "owned-one")
          ("upload-sample" "/sounds/two.ogg" "owned-two")
          ("remove-sample" "owned-one")
          ("upload-sample" "/sounds/new.ogg" "owned-one")
          ("remove-sample" "owned-one")))))))

(ert-deftest emacsvox-aural-transport-pulse-cleanup-after-player-removal ()
  "Shutdown and theme changes can finish if the player disappears."
  (let ((emacsvox-pactl
         (make-temp-name (expand-file-name "no-player-" temporary-file-directory)))
        (emacsvox-sounds-owned-samples (make-hash-table :test #'equal)))
    (puthash "owned-one" "one.ogg" emacsvox-sounds-owned-samples)
    (emacsvox-sounds-release-samples)
    (should (zerop (hash-table-count emacsvox-sounds-owned-samples)))))

(ert-deftest emacsvox-aural-transport-presents-mixed-face-heading-once ()
  "Formatting runs retain voices without repeating semantic heading feedback."
  (emacsvox-test--with-transport-scheme
    (emacsvox-test--transport-scheme
     '((:id heading-object
        :match (:role heading :requires (level))
        :render
        (:before
         ((:id heading-label :kind speech
           :text-template "Heading {level}")
          (:id heading-cue :kind cue :cue section))
         :after
         ((:id heading-state :kind speech :text "folded"))))
       (:id warning-run
        :match (:legacy-face font-lock-warning-face)
        :render
        (:before
         ((:id warning-cue :kind cue :cue warn-user))
        :content (:voice bolden)))
       (:id keyword-run
        :match (:legacy-face font-lock-keyword-face)
        :render (:content (:voice animate)))))
    (let ((text (copy-sequence "** TODO Mixed heading :tag:"))
          (voice-lock-mode t))
      (add-text-properties 0 2 '(face font-lock-comment-face) text)
      (add-text-properties 3 7 '(face font-lock-warning-face) text)
      (add-text-properties 8 21 '(face font-lock-keyword-face) text)
      (add-text-properties 22 27 '(face font-lock-constant-face) text)
      (cl-letf
          (((symbol-function 'tts-get-voice-command)
            (lambda (voice) (format "<%s>" voice))))
        (let* ((prepared
                (emacsvox-aural-prepare-text
                 text
                 '(:role heading :level 2 :states (folded)
                   :content "** TODO Mixed heading :tag:")
                 (emacsvox-test--transport-context 'org-mode)))
               (plans (emacsvox-test--concrete-plans-in prepared))
               (before-ids
                (mapcan
                 (lambda (plan)
                   (mapcar
                    #'emacsvox-aural-concrete-action-id
                    (emacsvox-aural-concrete-plan-before plan)))
                 plans))
               (after-ids
                (mapcan
                 (lambda (plan)
                   (mapcar
                    #'emacsvox-aural-concrete-action-id
                    (emacsvox-aural-concrete-plan-after plan)))
                 plans)))
          (should (> (length plans) 3))
          (should (= (cl-count 'heading-label before-ids) 1))
          (should (= (cl-count 'heading-cue before-ids) 1))
          (should (= (cl-count 'heading-state after-ids) 1))
          (should (= (cl-count 'warning-cue before-ids) 1))
          (should
           (equal
            (mapcar #'emacsvox-aural-concrete-plan-object-id plans)
            (make-list
             (length plans)
             (emacsvox-aural-concrete-plan-object-id (car plans)))))
          (should
           (emacsvox-aural-concrete-plan-object-start-p (car plans)))
          (should
           (emacsvox-aural-concrete-plan-object-end-p (car (last plans))))
          (should
           (equal
            (emacsvox-aural-concrete-content-voice-command
             (emacsvox-aural-concrete-plan-content
              (emacsvox-aural-concrete-plan-at 3 prepared)))
            (emacsvox-test--transport-adapter-command 'voice-bolden)))
          (should
           (equal
            (emacsvox-aural-concrete-content-voice-command
             (emacsvox-aural-concrete-plan-content
              (emacsvox-aural-concrete-plan-at 8 prepared)))
            (emacsvox-test--transport-adapter-command 'voice-animate))))))))

(ert-deftest emacsvox-aural-speak-line-object-labels-use-matching-facts ()
  "Object labels retain their matching input across mixed semantic runs."
  (require 'emacsvox-speak)
  (dolist (boundary-facts '(nil (:role heading :level 1)))
    (dolist (split '(nil t))
      (emacsvox-test--with-transport-scheme
        (emacsvox-test--transport-scheme
         '((:id selected-heading
            :match (:role heading :level 2)
            :render
            (:before ((:id start :kind speech :text-template "Heading {level}"))
             :after ((:id end :kind speech :text-template "End {level}"))))
           (:id other-heading
            :match (:role heading :level 1)
            :render
            (:before ((:id other :kind speech :text-template "Other {level}"))))))
        (let ((tts-speaker-process
               (make-pipe-process :name "aural-label-test" :noquery t))
              (tts-notify-process nil) (tts-default-voice 'neutral)
              (tts-quiet nil) (tts-stop-immediately nil)
              (emacsvox-show-point nil) (emacsvox-audio-indentation nil)
              (emacsvox-speak-messages nil)
              writes)
          (unwind-protect
              (with-temp-buffer
                (insert "Prefix Heading Suffix")
                (put-text-property 1 (point-max)
                                   emacsvox-aural-facts-property boundary-facts)
                (put-text-property 8 15 emacsvox-aural-facts-property
                                   '(:role heading :level 2))
                (when split
                  (put-text-property 10 15 'face 'font-lock-keyword-face))
                (goto-char 1)
                (cl-letf (((symbol-function 'process-send-string)
                           (lambda (_process text) (push text writes)))
                          ((symbol-function 'tts-get-voice-command)
                           (lambda (_voice) ""))
                          ((symbol-function 'tts-voice-reset-code) (lambda () "")))
                  (emacsvox-speak-line)
                  (emacsvox-aural-flush-pending-deliveries tts-speaker-process))
                (let ((wire (apply #'concat (nreverse writes))))
                  (should (= (length (split-string wire "Heading 2")) 2))
                  (should (= (length (split-string wire "End 2")) 2))
                  (should-not (string-match-p "Heading 1\\|End 1" wire))
                  (when boundary-facts (should (string-match-p "Other 1" wire)))))
            (delete-process tts-speaker-process)))))))

(ert-deftest emacsvox-aural-submit-object-tone-uses-matching-facts ()
  "Numeric actions freeze their own winning input, including across submits."
  (emacsvox-test--with-transport-scheme
    (emacsvox-test--transport-scheme
     '((:id heading-tone :match (:role heading :requires (level))
        :render (:before ((:id tone :kind tone :pitch (:fact level)
                          :duration 20))))))
    (cl-letf (((symbol-function 'tts-speak) #'ignore))
      (dolist (level '(2 3 2))
        (let* ((text (concat "Prefix "
                             (propertize "Heading" emacsvox-aural-facts-property
                                         (list :role 'heading :level level))))
               (submission (emacsvox-aural-submit text))
               (plans (emacsvox-aural-submission-plans submission)))
          (should (= level (emacsvox-aural-concrete-action-pitch
                            (car (emacsvox-aural-concrete-plan-before
                                  (car plans)))))))))))

(ert-deftest emacsvox-aural-transport-infers-or-honors-object-boundaries ()
  "Fact changes split inferred objects while an explicit identifier groups."
  (emacsvox-test--with-transport-scheme
    (let ((text (copy-sequence "FirstSecond"))
          (context (emacsvox-test--transport-context)))
      (add-text-properties
       0 5
       (list emacsvox-aural-facts-property '(:role heading :level 1))
       text)
      (add-text-properties
       5 11
       (list emacsvox-aural-facts-property '(:role heading :level 2))
       text)
      (let* ((inferred (emacsvox-aural-prepare-text text nil context))
             (plans (emacsvox-test--concrete-plans-in inferred)))
        (should (= (length plans) 2))
        (should-not
         (equal
          (emacsvox-aural-concrete-plan-object-id (car plans))
          (emacsvox-aural-concrete-plan-object-id (cadr plans)))))
      (add-text-properties
       0 11 (list emacsvox-aural-object-property 'heading-one) text)
      (let* ((explicit (emacsvox-aural-prepare-text text nil context))
             (plans (emacsvox-test--concrete-plans-in explicit)))
        (should (= (length plans) 2))
        (should
         (equal
          (mapcar #'emacsvox-aural-concrete-plan-object-id plans)
          '(heading-one heading-one)))
        (should
         (emacsvox-aural-concrete-plan-object-start-p (car plans)))
        (should-not
         (emacsvox-aural-concrete-plan-object-end-p (car plans)))
        (should
         (emacsvox-aural-concrete-plan-object-end-p (cadr plans)))))))

(ert-deftest emacsvox-aural-transport-emits-transition-edges-once ()
  "Adjacent matching runs share one transition entry and exit."
  (emacsvox-test--with-transport-scheme
    (emacsvox-test--transport-scheme
     '((:id warning-transition
        :match (:legacy-face font-lock-warning-face)
        :render
        (:before
         ((:id warning-enter :kind speech :text "warning begins"
           :anchor transition))
        :after
        ((:id warning-leave :kind speech :text "warning ends"
          :anchor transition))))))
    (let ((text (copy-sequence "abcdef"))
          (voice-lock-mode t))
      (add-text-properties
       1 3 '(face font-lock-warning-face personality first) text)
      (add-text-properties
       3 5 '(face font-lock-warning-face personality second) text)
      (cl-letf
          (((symbol-function 'tts-get-voice-command)
            (lambda (voice) (format "<%s>" voice))))
        (let* ((prepared
                (emacsvox-aural-prepare-text
                 text nil (emacsvox-test--transport-context)))
               (plans (emacsvox-test--concrete-plans-in prepared))
               (before
                (mapcan
                 (lambda (plan)
                   (mapcar
                    #'emacsvox-aural-concrete-action-id
                    (emacsvox-aural-concrete-plan-before plan)))
                 plans))
               (after
                (mapcan
                 (lambda (plan)
                   (mapcar
                    #'emacsvox-aural-concrete-action-id
                    (emacsvox-aural-concrete-plan-after plan)))
                 plans)))
          (should (= (length plans) 4))
          (should (equal before '(warning-enter)))
          (should (equal after '(warning-leave))))))))

(ert-deftest emacsvox-aural-submission-diagnostics-respect-source-visibility ()
  "Diagnostics and the final timeline should omit the same protected runs."
  (emacsvox-test--with-transport-scheme
    (ert-with-temp-directory directory
      (let* ((emacsvox-aural-diagnostic-log-file
              (expand-file-name "visibility.log" directory))
             (captured
              (with-temp-buffer
                (setq buffer-invisibility-spec '(folded))
                (insert (propertize "Keep" 'invisible 'other) " omit ")
                (overlay-put (make-overlay 6 10) 'invisible 'folded)
                (emacsvox-aural-source-substring (point-min) (point-max))))
             (buffer-invisibility-spec '(other))
             (raw (concat captured (propertize "raw" 'invisible 'other)
                          (propertize "passphrase" 'eww-form '(:type "password"))))
             (result (emacsvox-test--capture-native-timeline raw))
             (spans (plist-get (plist-get result :timeline) :spans))
             (spoken (mapconcat (lambda (span) (plist-get span :text)) spans "")))
        (should (string-match-p (rx "Keep" (+ blank) "hidden password") spoken))
        (with-temp-buffer
          (insert-file-contents emacsvox-aural-diagnostic-log-file)
          (goto-char (point-min))
          (let ((entry (read (current-buffer))))
            (should (eq (plist-get entry :event) 'submission-start))
            (should (equal (plist-get entry :content) "Keep  hidden password"))
            (should (= (plist-get entry :content-characters)
                       (length "Keep  hidden password"))))
          (should-not (string-match-p (rx (or "omit" "passphrase" "Keep  raw"))
                                      (buffer-string))))
        (should (equal raw "Keep omit rawpassphrase"))))))

(ert-deftest emacsvox-aural-source-backward-capture-keeps-overlay-facts ()
  "A backwards range must keep the same visibility, icons and face evidence."
  (require 'org)
  (emacsvox-test--with-transport-scheme
    (with-temp-buffer
      ;; Org does not mirror overlay visibility into buffer text.
      (let ((org-mode-hook nil)) (org-mode))
      (setq-local buffer-invisibility-spec '(example))
      (insert "First folded Last")
      (overlay-put (make-overlay 7 13) 'invisible 'example)
      (overlay-put (make-overlay 1 6) 'face 'bold)
      (overlay-put (make-overlay 14 18) 'auditory-icon 'mark-object)
      (let* ((forward (emacsvox-aural-source-substring (point-min) (point-max)))
             (backward (emacsvox-aural-source-substring (point-max) (point-min)))
             (result (emacsvox-test--capture-native-timeline backward))
             (spans (plist-get (plist-get result :timeline) :spans))
             (spoken (mapconcat (lambda (span) (plist-get span :text)) spans "")))
        (should (string-match-p (rx "First" (+ blank) "Last") spoken))
        (should (equal-including-properties backward forward))
        (should-not (string-search "folded" (prin1-to-string
                                               emacsvox-aural-presentation-history)))))))

(ert-deftest emacsvox-aural-submission-protects-secret-properties-and-overlays ()
  "The timeline reads visible values.  Records and password fields retain masks."
  (require 'wid-edit)
  (emacsvox-test--with-transport-scheme
    (dolist (kind '(text overlay widget legacy))
      (ert-info ((symbol-name kind))
        (ert-with-temp-directory directory
          (let* ((emacsvox-aural-diagnostic-log-file
                  (expand-file-name "secret.log" directory))
                 (secret "MangoSample")
                 (captured
                  (with-temp-buffer
                    (pcase kind
                      ('widget
                       (let ((field (widget-create 'editable-field :secret ?* :value secret)))
                         (widget-setup)
                         (should (equal (widget-value field) secret))
                         (emacsvox-aural-source-substring
                          (widget-field-start field) (widget-field-end field))))
                      ('legacy (propertize secret 'secret ?*))
                      (_
                       (insert secret)
                       (if (eq kind 'text)
                           (put-text-property (point-min) (point-max) 'secret ?*)
                         (overlay-put (make-overlay (point-min) (point-max)) 'secret ?*))
                       (emacsvox-aural-source-substring (point-min) (point-max))))))
                 (text (concat "Keep " captured " after"))
                 (result (emacsvox-test--capture-native-timeline text))
                 (spans (plist-get (plist-get result :timeline) :spans))
                 (spoken (mapconcat (lambda (span) (plist-get span :text)) spans "")))
            (should (equal spoken (if (eq kind 'widget) "Keep hidden password after"
                                    "Keep MangoSample after")))
            (let ((history (prin1-to-string emacsvox-aural-presentation-history)))
              (should (string-search "Keep hidden password after" history))
              (should-not (string-search secret history)))
            (unless (eq kind 'legacy)
              ;; Wid-edit stores the original character as the property value.
              (should-not (text-property-not-all 0 (length captured) 'secret nil captured))
              (should (eq (not (string-search secret captured)) (eq kind 'widget))))
            (with-temp-buffer
              (insert-file-contents emacsvox-aural-diagnostic-log-file)
              (should-not (string-search secret (buffer-string)))
              (should (string-search "Keep hidden password after" (buffer-string))))))))))

(ert-deftest emacsvox-aural-ordered-acceptance-respects-lane-interruption ()
  "A requested stop discards a pending preview and leaves the other lane alone."
  (emacsvox-test--with-transport-scheme
    (let* ((tts-speaker-process (make-pipe-process :name "lane-main" :noquery t))
           (tts-notify-process (make-pipe-process :name "lane-notify" :noquery t))
           (tts-program "log-null") (tts-quiet nil) (tts-stop-immediately nil)
           (tts-punctuation-mode 'all) (emacsvox-use-icons nil)
           (emacsvox-aural--pending-deliveries (make-hash-table :test #'equal))
           writes)
      (unwind-protect
          (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                    ((symbol-function 'process-send-string)
                     (lambda (process packet) (push (cons process packet) writes))))
            (dolist (interrupt '(none lane))
              (emacsvox-aural-submit "Preview" :module 'company :occasion 'navigation)
              (emacsvox-aural-submit "Other" :lane 'notification
                                     :delivery-policy 'replaceable)
              (should (= (hash-table-count emacsvox-aural--pending-deliveries) 2))
              (setq writes nil)
              (emacsvox-aural-submit "Accepted" :module 'company :occasion 'state-change
                                     :interruption-policy interrupt)
              (should (= (hash-table-count emacsvox-aural--pending-deliveries) 1))
              (should (= (length writes) 2))
              (should (eq tts-speaker-process (caar writes)))
              (should (eq tts-speaker-process (caadr writes)))
              (should (string-search "Accepted" (cdar writes)))
              (if (eq interrupt 'lane)
                  (should (equal "s\n" (cdadr writes)))
                (should (string-search "Preview" (cdadr writes))))
              (emacsvox-aural-flush-pending-deliveries tts-notify-process)
              (should (eq tts-notify-process (caar writes)))
              (should (string-search "Other" (cdar writes)))))
        (emacsvox-aural-cancel-pending-deliveries tts-speaker-process)
        (emacsvox-aural-cancel-pending-deliveries tts-notify-process)
        (delete-process tts-notify-process)
        (delete-process tts-speaker-process)))))

(ert-deftest emacsvox-aural-skipped-formatting-run-keeps-its-opening-actions ()
  "A separate initial voice can own a pause and a tone before the first word."
  (emacsvox-test--with-transport-scheme
    (dolist (prefix '(" \t " ";;; " "[] "))
      (let* ((text (concat (propertize prefix 'personality 'voice-bolden 'pause 150)
                           "Alpha"))
             (result (emacsvox-test--capture-native-timeline
                      text :occasion 'edit :facts '(:edit-operation deletion)))
             (timeline (plist-get result :timeline))
             (actions (plist-get timeline :actions)))
        (should (equal (mapcar (lambda (s) (plist-get s :text)) (plist-get timeline :spans))
                       '("Alpha")))
        (should (equal (mapcar (lambda (a) (plist-get a :type)) actions)
                       '("silence" "tone" "semantic_event")))
        (should (= (plist-get (car actions) :duration_ms) 150))
        (dolist (action actions)
          (should (equal (plist-get action :position)
                         '(:position "span_boundary" :span_id 1 :affinity "before"))))))))

(ert-deftest emacsvox-aural-whitespace-edit-keeps-only-its-actions ()
  "A cleaned-up deletion must play its configured tone without speaking spaces."
  (emacsvox-test--with-transport-scheme
    (dolist (text '("\n" " \t \n" "[]" ";;;"))
      (let* ((emacsvox-aural-presentation-history nil)
             (result (emacsvox-test--capture-native-timeline
                      text :occasion 'edit :facts '(:edit-operation deletion)))
             (wire (plist-get result :wire)))
        (should (string-match-p "t 500 75" wire))
        (should-not (string-match-p "q {" wire))
        (should (= (length emacsvox-aural-presentation-history) 1))
        (let* ((record (car emacsvox-aural-presentation-history))
               (plan (emacsvox-aural-presentation-record-plan record)))
          (should (eq (plist-get (emacsvox-aural-concrete-plan-facts plan) :edit-operation)
                      'deletion))
          (should-not (emacsvox-aural-concrete-content-text
                       (emacsvox-aural-concrete-plan-content plan))))))
    (dolist (text (list " " (propertize "secret" 'invisible t)))
      (let* ((emacsvox-aural-presentation-history nil)
             (result (emacsvox-test--capture-native-timeline
                      text :occasion 'edit :facts (unless (equal text " ") '(:edit-operation deletion)))))
        (should-not (string-match-p "t 500 75" (plist-get result :wire)))
        (should-not emacsvox-aural-presentation-history)))))

(ert-deftest emacsvox-aural-protected-descriptions-have-word-boundaries ()
  "Keep recorded placeholders separate from the public words around them."
  (emacsvox-test--with-transport-scheme
    (let ((password (propertize "RedApple" 'secret t))
          (hidden (propertize "GreenPear" 'emacsvox-aural--password-source 'hidden))
          (completion (let ((emacsvox-aural--private-completions t))
                        (emacsvox-aural--password-mask 7))))
      (dolist (case
               `((,(concat "Top" password "42") "Top hidden password 42")
                 (,(concat "Été" hidden "Après") "Été hidden text Après")
                 (,(concat "Name" completion) "Name hidden completion")
                 (,(concat hidden password) "hidden text hidden password")
                 (,(concat "Left" (propertize " " 'invisible t) hidden
                           (propertize " " 'invisible t) "Right")
                  "Left hidden text Right")
                 (,(concat "Start " hidden " end") "Start hidden text end")))
        (let* ((text (car case))
               (expected (cadr case))
               (result (emacsvox-test--capture-native-timeline text))
               (spans (plist-get (plist-get result :timeline) :spans)))
          (should (equal (mapconcat (lambda (span) (plist-get span :text)) spans "")
                         (cond ((string-suffix-p completion text) expected)
                               ((string-prefix-p "Left" text) "LeftGreenPearRight")
                               (t text))))
          (should (equal (emacsvox-aural--feedback-copy text) expected))
          (should-not (string-match-p (rx (or "RedApple" "GreenPear"))
                                      (prin1-to-string emacsvox-aural-presentation-history)))))
      (let ((name (concat (propertize "File" 'face 'bold) hidden ".txt")))
        (should (equal-including-properties
                 (emacsvox-aural--feedback-copy name)
                 (concat (propertize "File" 'face 'bold) " hidden text.txt")))
        (should (equal name "FileGreenPear.txt"))))))

(ert-deftest emacsvox-aural-diagnostics-omit-command-contents ()
  "Log the command without disclosing its captured values or recorded keys."
  (emacsvox-test--with-transport-scheme
    (let* ((file (make-temp-file "speech-commands-"))
           (private (propertize "Anemone" 'secret t))
           (emacsvox-aural-diagnostic-log-file file)
           records)
      (unwind-protect
          (progn
            (save-window-excursion
              (with-temp-buffer
                (switch-to-buffer (current-buffer))
                (local-set-key (kbd "<f8>")
                               (lambda ()
                                 (interactive)
                                 (emacsvox-aural-submit (concat "Field " private))))
                (cl-letf (((symbol-function 'tts-speak) #'ignore))
                  (execute-kbd-macro (kbd "<f8>")))))
            (dolist (command (list 'forward-char "Anemone" (vconcat "Anemone")))
              (emacsvox-aural-diagnostic-log-event 'test :command command))
            (with-temp-buffer
              (insert-file-contents file)
              (goto-char (point-min))
              (should-not (search-forward "Anemone" nil t))
              (condition-case nil
                  (while t (push (read (current-buffer)) records))
                (end-of-file nil)))
            (setq records (nreverse records))
            (should (equal (mapcar (lambda (record) (plist-get record :command))
                                   records)
                           '("anonymous command" "anonymous command"
                             forward-char "keyboard macro" "keyboard macro")))
            (should (equal (plist-get (car records) :content) "Field hidden password")))
        (delete-file file)))))

(ert-deftest emacsvox-aural-standalone-cue-keeps-the-source-label-private ()
  "Give local cue observers a protected label without a live buffer reference."
  (emacsvox-test--with-transport-scheme
    (with-temp-buffer
      (rename-buffer "Draft Pears" t)
      (let* ((emacsvox-aural--protected-source-name (cons (buffer-name) "Draft hidden text"))
             (emacsvox-aural--prepare-source-name-function nil)
             (emacsvox-use-icons t)
             (emacsvox-aural-presentation-history-limit 0)
             played received
             (emacsvox-aural-plan-presented-hook
              (list (lambda (plan) (push plan received)))))
        (cl-letf (((symbol-function 'emacsvox-sounds-play-concrete-cue)
                   (lambda (&rest _) (setq played t)))
                  ((symbol-function 'emacsvox-aural--ensure-speaker) #'ignore)
                  ((symbol-function 'tts--protocol-dispatch) #'ignore))
          (emacsvox-aural-present-legacy-icon 'left))
        (should played)
        (should (= 1 (length received)))
        (let ((context (emacsvox-aural-concrete-plan-context (car received))))
          (should (equal (plist-get context :source-buffer-name) "Draft hidden text"))
          (should-not (plist-get context :source-buffer)))
        (should-not (string-search "Pears" (prin1-to-string received)))
        (should-not emacsvox-aural-presentation-history)))))

(ert-deftest emacsvox-aural-standalone-cue-continues-after-an-observer-error ()
  "One failing callback should not abort the command after the sound starts."
  (emacsvox-test--with-transport-scheme
    (let* ((emacsvox-use-icons t)
           (emacsvox-aural-diagnostic-log-file nil)
           received dispatched
           (emacsvox-aural-plan-presented-hook
            (list (lambda (_) (error "Missing test description"))
                  (lambda (plan) (push plan received)))))
      (cl-letf (((symbol-function 'emacsvox-sounds-play-concrete-cue) #'ignore)
                ((symbol-function 'emacsvox-aural--ensure-speaker) #'ignore)
                ((symbol-function 'tts--protocol-dispatch)
                 (lambda () (setq dispatched t))))
        (emacsvox-aural-present-legacy-icon 'left))
      (should dispatched)
      (should (= 1 (length received)))
      (should (= 1 (length emacsvox-aural-presentation-history))))))

(ert-deftest emacsvox-aural-diagnostics-protect-observer-errors ()
  "A failing observer cannot copy masked input into the log or Messages."
  (let* ((file (make-temp-file "speech-observer-"))
         (tts-speaker-process (make-pipe-process :name "observer" :noquery t))
         (tts-notify-process tts-speaker-process)
         (tts-program "log-null") (tts-quiet nil)
         (emacsvox-speak-messages nil) (message-log-max 1000)
         (emacsvox-use-icons nil) (emacsvox-aural-presentation-history nil)
         (emacsvox-aural-diagnostic-log-file file)
         (field (propertize "Chrysanthemum" 'secret t))
         (emacsvox-aural-plan-presented-hook
          (list (lambda (_)
                  (cond
                   ((eq this-command 'in-field)
                    (error "Invalid %s" (substring-no-properties field)))
                   ((eq this-command 'outside)
                    (signal 'wrong-type-argument (list 'symbolp (list field))))
                   (t (error "Missing label"))))))
         (mark (with-current-buffer "*Messages*" (point-max-marker))))
    (unwind-protect
        (with-temp-buffer
          (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () "")))
            (dolist (this-command '(in-field outside simple))
              (when (eq this-command 'in-field) (insert field))
              (emacsvox-aural-submit (concat "Value " field) :module 'core)
              (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
              (erase-buffer)))
          (let ((messages (with-current-buffer "*Messages*"
                            (buffer-substring-no-properties mark (point-max))))
                (log (with-temp-buffer (insert-file-contents file) (buffer-string))))
            (should (= 3 (length emacsvox-aural-presentation-history)))
            (should (string-search "presentation-observer-error" log))
            (should (string-search "wrong-type-argument" log))
            (dolist (text (list messages log))
              (should (string-search "Missing label" text))
              (should-not (string-search "Chrysanthemum" text)))))
      (delete-process tts-speaker-process)
      (delete-file file))))

(provide 'emacsvox-aural-transport-tests)
;;; emacsvox-aural-transport-tests.el ends here
