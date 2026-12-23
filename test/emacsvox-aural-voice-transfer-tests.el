;;; emacsvox-aural-voice-transfer-tests.el --- ECI and Clarus copies -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later
;;; Commentary:
;; Test identity, sparse translation, review and the draft boundary.
;;; Code:
(require 'emacsvox-aural-voice-editor-tests)
(require 'emacsvox-aural-voice-transfer)
(require 'omnivox-parameters-tests)

(defconst emacsvox-transfer-test--inventory
  '(:engines ((:engine-id "openevv" :default-voice-id "v1"
               :voices ((:voice-id "v1") (:voice-id "v6") (:voice-id "v8")))
              (:engine-id "eloquence" :voices ((:voice-id "v1") (:voice-id "v6")))
              (:engine-id "clarus" :voices ((:voice-id "en-us:adult-male-1")
                                            (:voice-id "en-us:adult-female-2")
                                            (:voice-id "en-us:elderly-male-1" :availability unavailable))))))

(defconst emacsvox-transfer-test--source
  '(:id "from" :selector (:kind exact :scope local :engine-id "openevv" :voice-id "v1")
    :adjustments (:average-pitch 0 :pitch-range nil :stress 2 :richness 7)
    :native (:engine-id "openevv" :schema-id "openevv.eci-units.v1"
             :parameters (("head_size" :op set :value 63) ("roughness" :op set :value 0)
                          ("breathiness" :op default) ("speed" :op set :value 88)))))

(defconst emacsvox-transfer-test--clarus
  '(:kind exact :scope local :engine-id "clarus" :voice-id "en-us:adult-male-1"))

(defun emacsvox-transfer-test--snapshot (source)
  (list :language "en-US" :definition '(:family nil :average-pitch 3 :pitch-range 2 :stress nil :richness nil)
        :choices (list (copy-tree source)) :selectors (list (copy-tree (plist-get source :selector)))))

(defun emacsvox-transfer-test--catalogue (target schema keys)
  (list :engine-id (plist-get target :engine-id) :voice-id (plist-get target :voice-id)
        :identity (list :schema_id schema)
        :parameters
        (vconcat (mapcar (lambda (key)
                           (list :id key :label key :scope "voice" :adjustable t
                                 :default '(:reset_supported t) :availability '(:status "supported")
                                 :value_type '(:kind "integer" :minimum 0 :maximum 100))) keys))))

(ert-deftest emacsvox-transfer-matches-default-and-requires-manual-ambiguous-pairs ()
  (let* ((inventory emacsvox-transfer-test--inventory)
         (targets (emacsvox-aural-voice-transfer--targets '(:kind engine-default :engine-id "openevv") inventory)))
    (should (= 2 (length targets)))
    (should (member emacsvox-transfer-test--clarus (mapcar #'cdr targets)))
    (let ((other (emacsvox-aural-voice-transfer--targets
                  '(:kind exact :engine-id "openevv" :voice-id "v6") inventory)))
      (should (= 3 (length other)))
      (dolist (item other)
        (if (equal (plist-get (cdr item) :engine-id) "eloquence")
            (should (string-search "manual choice" (car item)))
          (should (equal "en-us:adult-female-2" (plist-get (cdr item) :voice-id))))))
    (should-error (emacsvox-aural-voice-transfer--targets
                   '(:kind exact :engine-id "clarus" :voice-id "en-gb:adult-male-1") inventory)
                  :type 'user-error)))

(ert-deftest emacsvox-transfer-sparse-defaults-and-zero-survive-clarus-roundtrip ()
  (let* ((source (copy-tree emacsvox-transfer-test--source))
         (before (emacsvox-transfer-test--snapshot source))
         (target emacsvox-transfer-test--clarus)
         (catalogue (emacsvox-transfer-test--catalogue
                     target "clarus.voice.v1" '("head-size" "roughness" "breathiness")))
         (proposal (emacsvox-aural-voice-transfer--proposal before source target catalogue))
         (after (plist-get proposal :snapshot))
         (row (cadr (emacsvox-aural-voice-editing--rows after))))
    (should (equal before (emacsvox-transfer-test--snapshot emacsvox-transfer-test--source)))
    (should (equal (plist-get after :definition) (plist-get before :definition)))
    (should (equal source (car (plist-get after :choices))))
    (should (equal (plist-get row :adjustments) '(:average-pitch 0 :pitch-range nil)))
    (should (equal (plist-get row :native)
                   '(:engine-id "clarus" :schema-id "clarus.voice.v1"
                     :parameters (("head-size" :op set :value 63) ("roughness" :op set :value 0)
                                  ("breathiness" :op default)))))
    (should (equal (sort (copy-sequence (plist-get proposal :skipped)) #'string<)
                   '("richness" "speed" "stress")))
    (let* ((to (plist-get source :selector))
           (cat (emacsvox-transfer-test--catalogue to "openevv.eci-units.v1" '("head_size" "roughness" "breathiness")))
           (back (emacsvox-aural-voice-transfer--proposal (emacsvox-transfer-test--snapshot row) row to cat)))
      (should (equal (plist-get (plist-get (cadr (plist-get (plist-get back :snapshot) :choices)) :native) :parameters)
                     (butlast (plist-get (plist-get source :native) :parameters)))))))

(ert-deftest emacsvox-transfer-eci-rechecks-engine-schema-voice-range-and-permission ()
  (let* ((source (copy-tree emacsvox-transfer-test--source))
         (target '(:kind exact :scope local :engine-id "eloquence" :voice-id "v1"))
         (catalogue (emacsvox-transfer-test--catalogue target "eloquence.eci-units.v1"
                                                       '("head_size" "roughness" "breathiness" "speed"))))
    (cl-flet ((copy-to-eci ()
                (emacsvox-aural-voice-transfer--proposal
                 (emacsvox-transfer-test--snapshot source) source target catalogue)))
      (should (= 4 (length (plist-get (copy-to-eci) :copied))))
      (setf (plist-get (aref (plist-get catalogue :parameters) 0) :adjustable) nil
            (plist-get (plist-get (aref (plist-get catalogue :parameters) 3) :value_type) :maximum) 80)
      (should (equal (plist-get (copy-to-eci) :skipped) '("head_size" "speed")))
      (setf (plist-get catalogue :voice-id) "v3")
      (should-not (plist-get (copy-to-eci) :copied))
      (setf (plist-get catalogue :voice-id) "v1" (plist-get (plist-get catalogue :identity) :schema_id) "unknown")
      (should-not (plist-get (copy-to-eci) :copied))
      (setf (plist-get (plist-get catalogue :identity) :schema_id) "eloquence.eci-units.v1"
            (plist-get (plist-get source :native) :schema-id) "unknown")
      (should-not (plist-get (copy-to-eci) :copied)))))

(ert-deftest emacsvox-transfer-review-compare-cancel-add-duplicate-and-undo ()
  (emacsvox-test--with-voice-editor
   (emacsvox-aural-voice-editor-open 'reading-owned 'bolden)
   (let* ((tts-speaker-process nil)
          (draft (emacsvox-aural-voice-editor--draft))
          (snapshot (emacsvox-transfer-test--snapshot emacsvox-transfer-test--source))
          heard)
     (setf (emacsvox-aural-voice-draft-working draft) (copy-tree snapshot))
     (emacsvox-aural-voice-editor--put :automatic-sample nil)
     (cl-letf (((symbol-function 'tts-voice-inventory) (lambda () emacsvox-transfer-test--inventory))
               ((symbol-function 'completing-read)
                (lambda (prompt items &rest _)
                  (if (string-match-p "Choice action" prompt)
                      (car (member "Copy tuning to another synthesiser" items))
                    (caar items))))
               ((symbol-function 'emacsvox-aural-voice-editor--start-entries)
                (lambda (_ entries _) (setq heard entries))))
       (emacsvox-aural-voice-editor-choice-actions "from")
       (let ((review (emacsvox-aural-voice-editor--get :transfer)))
         (should (string-match-p "Compare source and copy" (buffer-string)))
         (emacsvox-aural-voice-transfer--compare review)
         (should (equal (plist-get (plist-get (nth 1 heard) :selection) :choice-id) "from"))
         (should (equal (plist-get (plist-get (nth 3 heard) :selection) :choice-id)
                        (plist-get (plist-get review :proposal) :id)))
         (emacsvox-aural-voice-transfer--finish review)
         (should (equal snapshot (emacsvox-aural-voice-editor--working))))
       (emacsvox-aural-voice-transfer--start "from")
       (emacsvox-aural-voice-transfer--finish (emacsvox-aural-voice-editor--get :transfer) t)
       (should (= 2 (length (plist-get (emacsvox-aural-voice-editor--working) :choices))))
       (should-error (emacsvox-aural-voice-transfer--start "from") :type 'user-error)
       (emacsvox-aural-voice-editor-undo)
       (should (equal snapshot (emacsvox-aural-voice-editor--working)))
       (emacsvox-aural-voice-transfer--start "from")
       (cl-incf (emacsvox-aural-voice-draft-revision draft))
       (should-error (emacsvox-aural-voice-transfer--finish
                      (emacsvox-aural-voice-editor--get :transfer) t) :type 'user-error)))))

(ert-deftest emacsvox-transfer-busy-retries-without-editing-and-cancel-detaches ()
  (omnivox-parameters-test--with-lanes
   (emacsvox-test--with-voice-editor
    (let ((after-change-major-mode-hook nil))
      (emacsvox-aural-voice-editor-open 'reading-owned 'bolden))
    (let* ((tts-speaker-process speaker)
           (source emacsvox-transfer-test--source)
           (target emacsvox-transfer-test--clarus)
           (draft (emacsvox-aural-voice-editor--draft))
           (snapshot (emacsvox-transfer-test--snapshot source))
           (review (list :process speaker :epoch (omnivox-parameters--epoch speaker)
                         :revision (emacsvox-aural-voice-draft-revision draft)
                         :proposal nil :summary nil :waiter nil :retry nil))
           (deadline (+ (float-time) 5))
           (buffer (current-buffer)))
      (setf (emacsvox-aural-voice-draft-working draft) (copy-tree snapshot))
      (emacsvox-aural-voice-editor--put :transfer review)
      (emacsvox-aural-voice-transfer--receive
       buffer review source target "Clarus" deadline '(:status busy :retry-after-ms 50))
      (should-not (plist-get review :proposal))
      (omnivox-parameters-test--tick (plist-get review :retry))
      (should (= 1 (length omnivox-parameters-test--writes)))
      (let ((waiter (plist-get review :waiter)))
        (emacsvox-aural-voice-transfer--finish review)
        (should (omnivox-parameters--waiter-cancelled waiter)))
      (emacsvox-aural-voice-transfer--receive
       buffer review source target "Clarus" deadline '(:status ready))
      (should-not (plist-get review :proposal))
      (should (equal snapshot (emacsvox-aural-voice-editor--working)))))))

(provide 'emacsvox-aural-voice-transfer-tests)
;;; emacsvox-aural-voice-transfer-tests.el ends here
