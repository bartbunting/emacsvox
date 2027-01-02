;;; emacsvox-agent-shell-tests.el --- Tests for agent-shell speech -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; Deterministic speech tests for emacsvox-agent-shell.  The tests collect
;; ordered speech, interruption, auditory-icon, notification, and message
;; output without starting a live agent or speech server.

;;; Code:

(require 'button)
(require 'cl-lib)
(require 'ert)
(require 'map)
(require 'package)
(require 'seq)
(require 'subr-x)
(package-initialize)
(let* ((kind (or (getenv "EMACSVOX_AGENT_SHELL_TEST_LOAD") "source"))
       (suffix (pcase kind
                 ("source" ".el")
                 ("compiled" ".elc")
                 (_ (error "Unknown Agent Shell test load kind: %s" kind))))
       (directory (expand-file-name
                   "../lisp/integrations/agent-shell/"
                   (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise each internal module and the facade from the selected files.
  ;; Other dependencies retain the runner's policy.
  (dolist (entry '(("emacsvox-agent-shell-render" . emacsvox-agent-shell--semantic-block-type)
                   ("emacsvox-agent-shell-tables" . emacsvox-agent-shell--table-snapshot)
                   ("emacsvox-agent-shell-annotations" . emacsvox-agent-shell-list-annotations)
                   ("emacsvox-agent-shell-navigation" . emacsvox-agent-shell-next-block-at-point)
                   ("emacsvox-agent-shell-presentation" . emacsvox-agent-shell--effective-speech-level)
                   ("emacsvox-agent-shell-events" . emacsvox-agent-shell--handle-lifecycle-event)
                   ("emacsvox-agent-shell-frames" . emacsvox-agent-shell--each-destination)
                   ("emacsvox-agent-shell-interaction" . emacsvox-agent-shell--question-feedback)
                   ("emacsvox-agent-shell-motion" . emacsvox-agent-shell--vertical-motion-around)
                   ("emacsvox-agent-shell" . emacsvox-agent-shell-enable)))
    (let ((path (expand-file-name (concat (car entry) suffix) directory)))
      (load path nil nil t)
      (unless (equal (file-truename path)
                     (file-truename (symbol-file (cdr entry) 'defun)))
        (error "Agent Shell tests loaded the wrong implementation: %s" path)))))

(defvar emacsvox-agent-shell--advice-list)
(defvar emacsvox-agent-shell--lifecycle-subscription)
(defvar emacsvox-agent-shell--permission-action-cache)
(defvar emacsvox-agent-shell--permission-response-subscription)
(defvar emacsvox-agent-shell--permission-subscription)
(defvar emacsvox-agent-shell--pending-bodies)
(defvar emacsvox-agent-shell--pending-section-markers)
(defvar emacsvox-agent-shell--pending-speech-qualified-ids)
(defvar emacsvox-agent-shell--pending-speech-timer)
(defvar emacsvox-agent-shell--response-turn-active-p)
(defvar emacsvox-agent-shell--last-completed-answer)
(defvar emacsvox-agent-shell--latest-turn-outcome)
(defvar emacsvox-agent-shell--setting-warning-cache)
(defvar emacsvox-agent-shell--out-of-turn-bodies)
(defvar emacsvox-agent-shell--out-of-turn-delivered-ids)
(defvar emacsvox-agent-shell--out-of-turn-delivered-order)
(defvar emacsvox-agent-shell--out-of-turn-pending-ids)
(defvar emacsvox-agent-shell--out-of-turn-section-markers)
(defvar emacsvox-agent-shell--out-of-turn-speech-timer)
(defvar emacsvox-agent-shell--tool-call-status-cache)
(defvar emacsvox-agent-shell--tool-call-subscription)
(defvar emacsvox-agent-shell--markdown-face-voice-map)
(defvar emacsvox-agent-shell--markdown-unvoiced-faces)
(defvar emacsvox-agent-shell--chat-face-voice-map)
(defvar emacsvox-agent-shell--ui-face-voice-map)
(defvar emacsvox-agent-shell--ui-unvoiced-faces)
(defvar emacsvox-agent-shell-background-speech-level)
(defvar emacsvox-agent-shell--block-navigation-type)
(defvar emacsvox-agent-shell--block-repeat-map)
(defvar emacsvox-agent-shell--vertical-navigation-active-p)
(defvar emacsvox-agent-shell--vertical-navigation-origin)
(defvar emacsvox-agent-shell--line-navigation-speech-p)
(defvar emacsvox-agent-shell-line-speech-max-characters)
(defvar emacsvox-agent-shell-block-navigation-max-characters)
(defvar emacsvox-agent-shell-automatic-content-max-characters)
(defvar emacsvox-agent-shell-frame-permission-functions)
(defvar emacsvox-agent-shell-foreground-speech-level)
(defvar emacsvox-agent-shell--table-navigation-active)
(defvar emacsvox-agent-shell--table-quit-tick)
(defvar emacsvox-agent-shell--table-navigation-map)
(defvar emacsvox-agent-shell--table-navigation-table-start)
(defvar emacsvox-agent-shell--buffer-activation-active-p)
(defvar emacsvox-agent-shell--buffer-activation-values)
(defvar emacsvox-agent-shell--speech-control-active)
(defvar emacsvox-agent-shell--speech-control-map)
(defvar emacsvox-agent-shell-processing-end-icon)
(defvar emacsvox-agent-shell-processing-start-icon)
(defvar emacsvox-agent-shell-signal-processing)
(defvar emacsvox-agent-shell-speak-permissions)
(defvar emacsvox-agent-shell-speak-tool-calls)
(defvar emacsvox-agent-shell-table-data-position)
(defvar emacsvox-agent-shell-table-titles)
(defvar emacsvox-agent-shell-tool-output-verbosity)
(defvar emacsvox-agent-shell-speech-level)
(defvar emacsvox-agent-shell-status-speech-labels)
(defvar emacsvox-comint-autospeak)
(defvar emacsvox-aural-command-start-time)
(defvar tts-yank-excluded-properties)
(defvar ems--message-filter)
(defvar ems--speak-max-length)
(defvar agent-shell--state)
(defvar agent-shell-section-functions)
(defvar agent-shell-header-style)
(defvar agent-shell-mode-map)
(defvar agent-shell-show-context-usage-indicator)
(defvar agent-shell-show-usage-at-turn-end)
(defvar agent-shell-usage-expand-by-default)
(defvar agent-shell-show-session-id)
(defvar agent-shell-prompt-queue-merge)
(defvar agent-shell-ui--fold-toggle-state)
(defvar agent-shell-viewport-dismiss-on-send)
(defvar agent-shell-viewport--position-cache)
(defvar agent-shell-viewport-edit-mode-map)
(defvar agent-shell-viewport-edit-mode-hook)
(defvar agent-shell-viewport-view-mode-hook)

(declare-function emacsvox-agent-shell--execute-delayed-speech
                  "emacsvox-agent-shell" (buffer qualified-ids))
(declare-function emacsvox-agent-shell--effective-speech-level
                  "emacsvox-agent-shell-presentation" (&optional buffer))
(declare-function emacsvox-agent-shell--buffer-cleanup
                  "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell--block-locations
                  "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell--block-facts
                  "emacsvox-agent-shell" (type &optional event attributes))
(declare-function emacsvox-agent-shell--classify-block
                  "emacsvox-agent-shell"
                  (block-id &optional qualified-id state position))
(declare-function emacsvox-agent-shell--block-location-at-point
                  "emacsvox-agent-shell" (&optional position))
(declare-function emacsvox-agent-shell--block-type-minibuffer-setup
                  "emacsvox-agent-shell" (accept-key))
(declare-function emacsvox-agent-shell--accept-block-type-default
                  "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell--agent-answer-from-response
                  "emacsvox-agent-shell-render" (response &optional locate))
(declare-function emacsvox-agent-shell--latest-agent-answer-state
                  "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell--source-block-locations
                  "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell--source-block-summary
                  "emacsvox-agent-shell" (location))
(declare-function emacsvox-agent-shell-speak-last-response
                  "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell-speak-response-overview
                  "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell--jump-block-of-type
                  "emacsvox-agent-shell" (type direction &optional origin))
(declare-function emacsvox-agent-shell--buffer-setup
                  "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell--handle-permission-request
                  "emacsvox-agent-shell" (event))
(declare-function emacsvox-agent-shell--handle-permission-response
                  "emacsvox-agent-shell" (event))
(declare-function emacsvox-agent-shell--handle-tool-call-update
                  "emacsvox-agent-shell" (event))
(declare-function emacsvox-agent-shell--handle-lifecycle-event
                  "emacsvox-agent-shell" (event))
(declare-function emacsvox-agent-shell--header-state
                  "emacsvox-agent-shell-presentation" (&optional buffer))
(declare-function emacsvox-agent-shell--format-brief-header
                  "emacsvox-agent-shell-presentation" (state))
(declare-function emacsvox-agent-shell--format-full-header
                  "emacsvox-agent-shell-presentation" (state))
(declare-function emacsvox-agent-shell--lifecycle-event-cleanup
                  "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell--lifecycle-event-setup
                  "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell--markdown-table-region-at-point
                  "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell--permission-button-feedback
                  "emacsvox-agent-shell" (&optional entry-occasion))
(declare-function emacsvox-agent-shell--permission-event-cleanup
                  "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell--permission-event-setup
                  "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell--set-session-model-around
                  "emacsvox-agent-shell-interaction"
                  (original-function &rest arguments))
(declare-function emacsvox-agent-shell--set-session-mode-around
                  "emacsvox-agent-shell-interaction"
                  (original-function &rest arguments))
(declare-function emacsvox-agent-shell--cycle-session-mode-around
                  "emacsvox-agent-shell-interaction"
                  (original-function &rest arguments))
(declare-function emacsvox-agent-shell--session-focused-p
                  "emacsvox-agent-shell-presentation" (&optional buffer))
(declare-function emacsvox-agent-shell--session-buffer
                  "emacsvox-agent-shell-presentation" (&optional buffer))
(declare-function emacsvox-agent-shell--speak-focus-header-if-needed
                  "emacsvox-agent-shell-presentation" ())
(declare-function emacsvox-agent-shell--prepare-speech-text
                  "emacsvox-agent-shell-motion" (text))
(declare-function emacsvox-agent-shell--chat-overlay-tag
                  "emacsvox-agent-shell-motion" (overlay))
(declare-function emacsvox-agent-shell--chat-overlay-category
                  "emacsvox-agent-shell-motion" (overlay))
(declare-function emacsvox-agent-shell--replace-status-icons-for-speech
                  "emacsvox-agent-shell-motion" (text))
(declare-function emacsvox-agent-shell--remove-visual-chrome-for-speech
                  "emacsvox-agent-shell-render" (text))
(declare-function emacsvox-agent-shell--record-response-section
                  "emacsvox-agent-shell" (range))
(declare-function emacsvox-agent-shell--record-out-of-turn-snapshot
                  "emacsvox-agent-shell" (snapshot))
(declare-function emacsvox-agent-shell--deliver-out-of-turn-pending
                  "emacsvox-agent-shell" (buffer))
(declare-function emacsvox-agent-shell--section-marker-snapshot
                  "emacsvox-agent-shell" (qualified-id pair))
(declare-function emacsvox-agent-shell--semantic-block-type
                  "emacsvox-agent-shell-render"
                  (qualified-id state &optional position text))
(declare-function emacsvox-agent-shell--response-overview
                  "emacsvox-agent-shell" (answer))
(declare-function emacsvox-agent-shell--out-of-turn-cleanup
                  "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell--response-section-cleanup
                  "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell--response-section-setup
                  "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell--speech-copy-without-yank-handler
                  "emacsvox-agent-shell-render" (text))
(declare-function emacsvox-agent-shell--install-speech-control-bindings
                  "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell--filter-vertical-toggle-hint
                  "emacsvox-agent-shell-motion" ())
(declare-function emacsvox-agent-shell--semantic-item-feedback
                  "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell--restore-message-filter
                  "emacsvox-agent-shell-motion" ())
(declare-function emacsvox-agent-shell--vertical-toggle-hint-cleanup
                  "emacsvox-agent-shell-motion" ())
(declare-function emacsvox-agent-shell--vertical-toggle-hint-setup
                  "emacsvox-agent-shell-motion" ())
(declare-function emacsvox-agent-shell--vertical-navigation-pre-command
                  "emacsvox-agent-shell-motion" ())
(declare-function emacsvox-agent-shell--vertical-navigation-post-command
                  "emacsvox-agent-shell-motion" ())
(declare-function emacsvox-agent-shell--next-line-around
                  "emacsvox-agent-shell-motion"
                  (original-function &rest arguments))
(declare-function emacsvox-agent-shell--previous-line-around
                  "emacsvox-agent-shell-motion"
                  (original-function &rest arguments))
(declare-function emacsvox-agent-shell--beginning-of-visual-line-around
                  "emacsvox-agent-shell-motion"
                  (original-function &rest arguments))
(declare-function emacsvox-agent-shell--end-of-visual-line-around
                  "emacsvox-agent-shell-motion"
                  (original-function &rest arguments))
(declare-function emacsvox-agent-shell--speak-line-around
                  "emacsvox-agent-shell-motion" (original-function &rest arguments))
(declare-function emacsvox-agent-shell--toggle-fragment-around
                  "emacsvox-agent-shell" (original-function &rest arguments))
(declare-function emacsvox-agent-shell--toggle-fragment-action-around
                  "emacsvox-agent-shell"
                  (original-function &rest arguments))
(declare-function emacsvox-agent-shell--toggle-all-fragments-around
                  "emacsvox-agent-shell" (original-function &rest arguments))
(declare-function emacsvox-agent-shell-next-block-of-type
                  "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell-next-block-at-point
                  "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell-previous-block-of-type
                  "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell-previous-block-at-point
                  "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell-cycle-speech-level
                  "emacsvox-agent-shell-interaction" (&optional reset))
(declare-function emacsvox-agent-shell-select-background-speech-level
                  "emacsvox-agent-shell-interaction" ())
(declare-function emacsvox-agent-shell-select-speech-level
                  "emacsvox-agent-shell-interaction" ())
(declare-function emacsvox-agent-shell--speak-content
                  "emacsvox-agent-shell-presentation" (content block-type))
(declare-function emacsvox-agent-shell--tool-call-block-handled-p
                  "emacsvox-agent-shell" (block-id))
(declare-function emacsvox-agent-shell--tool-call-event-cleanup
                  "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell--tool-call-event-setup
                  "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell--table-cell-feedback
                  "emacsvox-agent-shell-tables" ())
(declare-function emacsvox-agent-shell--table-navigation-cleanup
                  "emacsvox-agent-shell-tables" ())
(declare-function emacsvox-agent-shell--table-navigation-post-command
                  "emacsvox-agent-shell-tables" ())
(declare-function emacsvox-agent-shell--table-navigation-pre-command
                  "emacsvox-agent-shell-tables" ())
(declare-function emacsvox-agent-shell--table-navigation-setup
                  "emacsvox-agent-shell-tables" ())
(declare-function emacsvox-agent-shell--table-between
                  "emacsvox-agent-shell-tables" (origin destination direction))
(declare-function emacsvox-agent-shell--viewport-submit-announcement
                  "emacsvox-agent-shell-interaction"
                  (disposition keep-composing dismiss))
(declare-function emacsvox-agent-shell--viewport-submit-disposition
                  "emacsvox-agent-shell-interaction" ())
(declare-function emacsvox-agent-shell-disable "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell-enable "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell-speech-setup
                  "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell-speak-header
                  "emacsvox-agent-shell-presentation" ())
(declare-function emacsvox-agent-shell-speak-source-block
                  "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell-copy-source-block
                  "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell-table-select-speaking-method
                  "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell-table-copy-cell
                  "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell-table-copy-column
                  "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell-table-copy-row
                  "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell-table-exit-backward
                  "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell-table-exit-forward
                  "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell-table-next-column
                  "emacsvox-agent-shell" (&optional count))
(declare-function emacsvox-agent-shell-table-next-row
                  "emacsvox-agent-shell" (&optional count))
(declare-function emacsvox-agent-shell-table-previous-column
                  "emacsvox-agent-shell" (&optional count))
(declare-function emacsvox-agent-shell-table-previous-row
                  "emacsvox-agent-shell" (&optional count))
(declare-function emacsvox-agent-shell-table-speak-cell
                  "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell-table-speak-column
                  "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell-table-speak-context
                  "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell-table-speak-dimensions
                  "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell-table-speak-row
                  "emacsvox-agent-shell" ())

(declare-function agent-shell--make-permission-button
                  "agent-shell" (&rest arguments))
(declare-function agent-shell--format-plan "agent-shell" (entries))
(declare-function agent-shell--save-tool-call
                  "agent-shell" (state tool-call-id tool-call))
(declare-function agent-shell-ui--toggle-fragment-at-point
                  "agent-shell-ui" ())
(declare-function agent-shell-markdown-replace-markup
                  "agent-shell-markdown" (&rest arguments))
(declare-function agent-shell-ui-make-fragment-model
                  "agent-shell-ui" (&rest arguments))
(declare-function agent-shell-ui-update-fragment
                  "agent-shell-ui" (model &rest arguments))

(defconst emacsvox-agent-shell-test--fixture-directory
  (file-name-as-directory
   (expand-file-name
    "fixtures/agent-shell"
    (file-name-directory (or load-file-name buffer-file-name))))
  "Directory containing deterministic Agent Shell traffic fixtures.")

(defconst emacsvox-agent-shell-test--repository-directory
  (file-name-as-directory
   (expand-file-name
    "../" (file-name-directory (or load-file-name buffer-file-name))))
  "Repository root used by Agent Shell documentation checks.")

(defmacro emacsvox-agent-shell-test--capture-events (&rest body)
  "Run BODY and return ordered speech, stop, icon, and message events."
  (declare (indent 0) (debug t))
  (let ((event-log (make-symbol "event-log")))
    `(let ((emacsvox-agent-shell-foreground-speech-level 'full)
           (emacsvox-agent-shell-background-speech-level 'full)
           (,event-log nil))
       (cl-letf (((symbol-function 'tts-speak)
                  (lambda (text)
                    (push (list 'speak text) ,event-log)))
                 ((symbol-function 'tts-notify)
                  (lambda (text &optional _dont-log)
                    (push (list 'notify text) ,event-log)))
                 ((symbol-function 'tts-notify-icon)
                  (lambda (icon)
                    (push (list 'notify-icon icon) ,event-log)))
                 ((symbol-function 'tts-stop)
                  (lambda (&optional all)
                    (push (list 'stop all) ,event-log)))
                 ((symbol-function 'emacsvox-icon)
                  (lambda (icon)
                    (push (list 'icon icon) ,event-log)))
                 ((symbol-function 'emacsvox-aural-submit)
                  (lambda (text &rest arguments)
                    (let ((notify (eq (plist-get arguments :lane) 'notification))
                          (facts
                           (or
                            (plist-get arguments :facts)
                            emacsvox-aural-submission-facts)))
                      (dolist
                          (action
                           (plist-get arguments :compatibility-actions))
                        (when
                            (eq
                             (emacsvox-aural-compatibility-action-kind action)
                             'legacy-icon)
                          (push
                           (list
                            (if notify 'notify-icon 'icon)
                            (emacsvox-aural-compatibility-action-value action))
                           ,event-log)))
                      (when (and
                             (eq (plist-get facts :role) 'agent-tool)
                             (plist-get facts :agent-tool-status))
                        (push
                         (list
                          (if notify 'notify-icon 'icon)
                          (pcase (plist-get facts :agent-tool-status)
                            ('completed 'task-done)
                            ('failed 'warn-user)
                            ('in-progress 'progress)
                            (_ 'item)))
                         ,event-log))
                      (push (list (if notify 'notify 'speak) text) ,event-log))))
                 ((symbol-function 'emacsvox-aural-submit-actions)
                  (lambda (&rest arguments)
                    (let ((notify (eq (plist-get arguments :lane) 'notification))
                          (facts
                           (or
                            (plist-get arguments :facts)
                            emacsvox-aural-submission-facts)))
                      (dolist
                          (action
                           (plist-get arguments :compatibility-actions))
                        (when
                            (eq
                             (emacsvox-aural-compatibility-action-kind action)
                             'legacy-icon)
                          (push
                           (list
                            (if notify 'notify-icon 'icon)
                            (emacsvox-aural-compatibility-action-value action))
                           ,event-log)))
                      (when (and
                             (eq (plist-get facts :role) 'agent-tool)
                             (plist-get facts :agent-tool-status))
                        (push
                         (list
                          (if notify 'notify-icon 'icon)
                          (pcase (plist-get facts :agent-tool-status)
                            ('completed 'task-done)
                            ('failed 'warn-user)
                            ('in-progress 'progress)
                            (_ 'item)))
                         ,event-log)))))
                 ((symbol-function 'message)
                  (lambda (format-string &rest arguments)
                    (let ((text (apply #'format-message format-string arguments)))
                      (push (list 'message text) ,event-log)
                      text)))
                 ((symbol-function 'emacsvox-agent-shell--session-focused-p)
                  (lambda (&optional _buffer) t)))
         ,@body
         (nreverse ,event-log)))))

(defmacro emacsvox-agent-shell-test--capture-presentations (&rest body)
  "Run BODY and return aural facts observed by compatibility output."
  (declare (indent 0) (debug t))
  (let ((presentations (make-symbol "presentations")))
    `(let ((,presentations nil))
       (cl-labels
           ((capture
             (kind value)
             (push
              (list
               kind value
               (copy-tree emacsvox-aural-submission-facts)
               emacsvox-aural-submission-module
               emacsvox-aural-submission-occasion
               (copy-tree emacsvox-aural-submission-context))
              ,presentations))
            (capture-native
             (kind value arguments)
             (let* ((facts
                     (or
                      (plist-get arguments :facts)
                      emacsvox-aural-submission-facts))
                    (module
                     (or
                      emacsvox-aural-submission-module
                      (plist-get arguments :module)))
                    (occasion
                     (or
                      emacsvox-aural-submission-occasion
                      (plist-get arguments :occasion)))
                    (context
                     (or
                      emacsvox-aural-submission-context
                      (plist-get arguments :context)
                      (emacsvox-aural-capture-context module occasion))))
               (push
                (list
                 kind value (copy-tree facts) module occasion
                 (copy-tree context))
                ,presentations))))
         (cl-letf
             (((symbol-function 'emacsvox-icon)
               (lambda (icon) (capture 'icon icon)))
              ((symbol-function 'tts-notify-icon)
               (lambda (icon) (capture 'notify-icon icon)))
              ((symbol-function 'tts-speak)
               (lambda (text) (capture 'speak text)))
              ((symbol-function 'emacsvox-aural-submit)
               (lambda (text &rest arguments)
                 (capture-native 'submit text arguments)))
              ((symbol-function 'emacsvox-aural-submit-actions)
               (lambda (&rest arguments)
                 (capture-native 'submit-actions nil arguments)))
              ((symbol-function 'tts-notify)
               (lambda (text &optional _) (capture 'notify text)))
              ((symbol-function 'message)
               (lambda (format-string &rest arguments)
                 (capture
                  'message
                  (apply #'format-message format-string arguments))))
              ((symbol-function
                'emacsvox-agent-shell--session-focused-p)
               (lambda (&optional _) t)))
           ,@body
           (nreverse ,presentations))))))

(defun emacsvox-agent-shell-test--insert-live-chat-input (draft)
  "Insert a labeled live prompt containing DRAFT and return its bounds."
  (setq major-mode 'agent-shell-mode)
  (setq-local shell-maker--config
              (agent-shell--make-shell-maker-config :prompt "Codex> "))
  (set-syntax-table (copy-syntax-table (syntax-table)))
  (modify-syntax-entry ?\n ">" (syntax-table))
  (setq-local
   agent-shell--state
   '((:agent-config . ((:mode-line-name . "Codex"))))
   agent-shell-chat--labeled t)
  (insert "Earlier response\n\n")
  (let ((prompt-start (copy-marker (point) nil)))
    (insert
     (propertize
      "Codex> "
      'font-lock-face '(comint-highlight-prompt comint-highlight-prompt)
      'field 'output
      'rear-nonsticky '(field font-lock-face)))
    (let ((input-start (copy-marker (point) nil)))
      (setq-local comint-last-prompt
                  (cons prompt-start (copy-marker input-start nil)))
      (insert draft)
      (let ((agent-shell-prompt-bar-mode nil))
        (agent-shell-chat--relabel))
      (cons (marker-position input-start) (point-max)))))

(defun emacsvox-agent-shell-test--face-at-text (string text)
  "Return STRING's face at the first occurrence of TEXT."
  (when-let* ((position (string-match (regexp-quote text) string)))
    (get-text-property position 'face string)))

(defun emacsvox-agent-shell-test--mapped-voices (string)
  "Return voices mapped from STRING's face runs, in order."
  (let ((position 0)
        (end (length string))
        voices)
    (while (< position end)
      (when-let* ((face (get-text-property position 'face string))
                  (voice (tts-get-voice-for-face face)))
        (push voice voices))
      (setq position
            (next-single-property-change position 'face string end)))
    (nreverse voices)))

(defun emacsvox-agent-shell-test--assert-automatic-preview
    (source spoken limit)
  "Assert SPOKEN is an exact bounded automatic preview of SOURCE under LIMIT."
  (should (<= (length spoken) limit))
  (should
   (string-match
    (concat
     " \\[automatic speech shortened: \\([0-9]+\\) "
     "character\\(?:s\\)? omitted across \\([0-9]+\\) "
     "line\\(?:s\\)?\\.")
    spoken))
  (let* ((cut (match-beginning 0))
         (characters (string-to-number (match-string 1 spoken)))
         (lines (string-to-number (match-string 2 spoken))))
    (should (equal (substring source 0 cut) (substring spoken 0 cut)))
    (should (= characters (- (length source) cut)))
    (should (= lines (1+ (cl-count ?\n source :start cut))))))

(defun emacsvox-agent-shell-test--public-key-bindings (keymap &optional all)
  "Return public Emacsvox Agent Shell bindings in KEYMAP.
With ALL, include private and shared Emacsvox commands for conflict auditing."
  (cl-labels
      ((walk
        (map prefix)
        (let (bindings)
          (map-keymap
           (lambda (event binding)
             (let ((key (vconcat prefix (vector event)))
                   (binding (if (eq (car-safe binding) 'menu-item)
                                (nth 2 binding)
                              binding)))
               (cond
                ((keymapp binding)
                 (setq bindings (nconc bindings (walk binding key))))
                ((and
                  (symbolp binding)
                  (string-prefix-p
                   (if all "emacsvox-" "emacsvox-agent-shell-") (symbol-name binding))
                  (or all (not (string-match-p "--" (symbol-name binding)))))
                 (push (cons (key-description key) binding) bindings)))))
           map)
          bindings)))
    (walk keymap [])))

(defun emacsvox-agent-shell-test--speak-pending (entries)
  "Speak pending ENTRIES and return captured events.
ENTRIES is an alist of qualified block IDs to body strings."
  (let ((buffer (generate-new-buffer " *emacsvox-agent-shell-test*")))
    (unwind-protect
        (with-current-buffer buffer
          (setq-local emacsvox-comint-autospeak t)
          (setq-local emacsvox-agent-shell--pending-bodies
                      (make-hash-table :test #'equal))
          (dolist (entry entries)
            (puthash (car entry) (cdr entry)
                     emacsvox-agent-shell--pending-bodies))
          (setq-local emacsvox-agent-shell--pending-speech-qualified-ids
                      (mapcar #'car entries))
          (emacsvox-agent-shell-test--capture-events
            (emacsvox-agent-shell--execute-delayed-speech
             buffer
             emacsvox-agent-shell--pending-speech-qualified-ids)))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(defun emacsvox-agent-shell-test--pending-marker-body (qualified-id)
  "Return QUALIFIED-ID's currently marked response body."
  (when-let* ((pair
               (and
                (hash-table-p
                 emacsvox-agent-shell--pending-section-markers)
                (gethash
                 qualified-id
                 emacsvox-agent-shell--pending-section-markers)))
              (body-start (marker-position (car pair)))
              (body-end (marker-position (cdr pair))))
    (buffer-substring body-start body-end)))

(defun emacsvox-agent-shell-test--fixture-path (filename)
  "Return the agent-shell traffic fixture path for FILENAME."
  (let ((path (expand-file-name
               filename
               emacsvox-agent-shell-test--fixture-directory)))
    (unless (file-readable-p path)
      (ert-fail (format "Unreadable agent-shell fixture: %s" path)))
    path))

(defmacro emacsvox-agent-shell-test--with-rendered-table (source &rest body)
  "Render Markdown table SOURCE in a temporary buffer, then run BODY."
  (declare (indent 1) (debug t))
  `(with-temp-buffer
     (insert ,source)
     (agent-shell-markdown-replace-markup)
     ,@body))

(defmacro emacsvox-agent-shell-test--with-rendered-source-blocks (&rest body)
  "Render two fenced source blocks in a temporary buffer, then run BODY."
  (declare (indent 0) (debug t))
  `(with-temp-buffer
     (insert
      (concat "before\n"
              "```elisp\n(message \"hello\")\n(+ 1 2)\n```\n"
              "between\n"
              "```python\nprint(\"hello\")\n```\n"
              "after\n"))
     (agent-shell-markdown-replace-markup)
     ,@body))

(cl-defun emacsvox-agent-shell-test--render-response-section
    (&key namespace-id block-id label-left label-right body group-id
          group-label append create-new)
  "Render and publish one response section update for deterministic tests."
  (let ((range
         (agent-shell-ui-update-fragment
          (agent-shell-ui-make-fragment-model
           :namespace-id namespace-id :block-id block-id
           :label-left label-left :label-right label-right :body body
           :group-id group-id :group-label group-label)
          :append append :create-new create-new :navigation 'never)))
    (when-let* ((body-range (map-elt range :body)))
      (let ((inhibit-read-only t))
        (save-restriction
          (narrow-to-region (map-elt body-range :start)
                            (map-elt body-range :end))
          (agent-shell-markdown-replace-markup))))
    (run-hook-with-args 'agent-shell-section-functions range)
    range))

(defun emacsvox-agent-shell-test--rendered-interaction-response ()
  "Return a rendered response containing answer and non-answer fragments."
  (with-temp-buffer
    (setq-local agent-shell-section-functions nil)
    (emacsvox-agent-shell-test--render-response-section
     :namespace-id "turn-1" :block-id "1-agent_message_chunk"
     :body "**First answer**")
    (emacsvox-agent-shell-test--render-response-section
     :namespace-id "turn-1" :block-id "2-agent_thought_chunk"
     :body "Private reasoning" :create-new t)
    (emacsvox-agent-shell-test--render-response-section
     :namespace-id "turn-1" :block-id "tool-123"
     :body "Tool output" :create-new t)
    (emacsvox-agent-shell-test--render-response-section
     :namespace-id "turn-1" :block-id "reader-plan"
     :body "Private plan" :create-new t)
    (emacsvox-agent-shell-test--render-response-section
     :namespace-id "turn-1" :block-id "3-agent_message_chunk"
     :body "`Second answer`" :create-new t)
    (buffer-string)))

(defmacro emacsvox-agent-shell-test--with-semantic-blocks (&rest body)
  "Create representative agent-shell transcript blocks, then run BODY."
  (declare (indent 0) (debug t))
  `(with-temp-buffer
     (insert "Transcript start\n")
     (insert
      (propertize "Codex> "
                  'font-lock-face 'agent-shell-prompt))
     (insert "first request\ncontinued request")
     (insert
      (propertize "<shell-maker-end-of-prompt>"
                  'shell-maker--marker t
                  'invisible t))
     (insert "\n")
     (agent-shell-ui-update-fragment
      (agent-shell-ui-make-fragment-model
       :namespace-id "1" :block-id "1-agent_message_chunk"
       :body "First answer\nwith a second line")
      :navigation 'never :expanded t)
     (agent-shell-ui-update-fragment
     (agent-shell-ui-make-fragment-model
       :namespace-id "1" :block-id "2-agent_thought_chunk"
       :label-left
       (propertize
        "Thinking" 'font-lock-face 'agent-shell-section-heading)
       :body
       (propertize
        "Reasoning"
        'face 'agent-shell-thought-body
        'font-lock-face 'agent-shell-thought-body)
       :group-id "activity-1"
       :group-label "Thought, read a file" :group-expanded nil)
      :expanded nil)
     (agent-shell-ui-update-fragment
      (agent-shell-ui-make-fragment-model
       :namespace-id "1" :block-id "tool-123"
       :label-left "completed" :label-right "Read file"
       :body "Tool output\nsecond line" :group-id "activity-1"
       :group-label "Thought, read a file" :group-expanded nil)
      :expanded nil)
     (agent-shell-ui-update-fragment
      (agent-shell-ui-make-fragment-model
       :namespace-id "1" :block-id "plan"
       :label-left "Plan" :body "One step")
      :expanded t)
     (agent-shell-ui-update-fragment
      (agent-shell-ui-make-fragment-model
       :namespace-id "1" :block-id "permission-tool-456"
       :body "Allow writing the file?")
      :navigation 'never :expanded t)
     (agent-shell-ui-update-fragment
      (agent-shell-ui-make-fragment-model
       :namespace-id "1" :block-id "failed-request-id:2"
       :body "Request failed")
      :expanded t)
     (agent-shell-ui-update-fragment
      (agent-shell-ui-make-fragment-model
       :namespace-id "1" :block-id "3-agent_message_chunk"
       :body "Second answer")
      :navigation 'never :expanded t)
     (setq major-mode 'agent-shell-mode)
     ,@body))

(defun emacsvox-agent-shell-test--table-entry (command mode direction)
  "Navigate with COMMAND in MODE across a real block containing a table.
Return speech events plus the target character.  DIRECTION is `forward' or
`backward'."
  (with-temp-buffer
    (let ((response-start (point))
          response-end next-start)
      (insert "thinking\nbefore\n| A | B |\n|---|---|\n| 1 | 2 |\nafter\n")
      (setq response-end (point))
      (insert "\n")
      (setq next-start (point))
      (insert "next item\n")
      (put-text-property
       response-start response-end 'agent-shell-ui-state
       '((:qualified-id . "response") (:navigatable . t)))
      (put-text-property
       next-start (point-max) 'agent-shell-ui-state
       '((:qualified-id . "next") (:navigatable . t))))
    (agent-shell-markdown-replace-markup)
    (goto-char (point-min))
    (let ((emacsvox-agent-shell-table-titles '(column))
          (emacsvox-agent-shell-table-data-position 'first))
      (setq major-mode mode)
      (if (eq direction 'forward)
          (goto-char (point-min))
        (goto-char (point-min))
        (search-forward "next item")
        (backward-char (length "next item")))
      (cl-letf (((symbol-function 'shell-maker-busy) (lambda () t))
                ((symbol-function 'comint-next-prompt) (lambda (&rest _) nil))
                ((symbol-function 'agent-shell-next-permission-button)
                 (lambda () nil))
                ((symbol-function 'agent-shell-previous-permission-button)
                 (lambda () nil))
                ((symbol-function 'agent-shell-viewport--prompt-start)
                 (lambda () nil))
                ((symbol-function 'agent-shell-viewport--response-start)
                 (lambda () nil)))
        (let ((events
               (emacsvox-agent-shell-test--capture-events
                 (call-interactively command))))
          (list events (char-after)))))))

(defun emacsvox-agent-shell-test--read-traffic (filename)
  "Read agent-shell traffic fixture FILENAME as Lisp data."
  (with-temp-buffer
    (insert-file-contents
     (emacsvox-agent-shell-test--fixture-path filename))
    (goto-char (point-min))
    (read (current-buffer))))

(defun emacsvox-agent-shell-test--permission-requests (filename)
  "Return incoming permission requests from traffic fixture FILENAME."
  (seq-filter
   (lambda (item)
     (and (eq (map-elt item :direction) 'incoming)
          (equal (map-nested-elt item '(:object method))
                 "session/request_permission")))
   (emacsvox-agent-shell-test--read-traffic filename)))

(defun emacsvox-agent-shell-test--session-updates (filename update-type)
  "Return UPDATE-TYPE notifications from traffic fixture FILENAME."
  (seq-filter
   (lambda (item)
     (and (eq (map-elt item :direction) 'incoming)
          (equal (map-nested-elt item '(:object method)) "session/update")
          (equal (map-nested-elt
                  item '(:object params update sessionUpdate))
                 update-type)))
   (emacsvox-agent-shell-test--read-traffic filename)))

(defun emacsvox-agent-shell-test--normalized-tool-call (raw-tool-call)
  "Normalize RAW-TOOL-CALL into the public event representation."
  (list (cons :title (map-elt raw-tool-call 'title))
        (cons :status (map-elt raw-tool-call 'status))
        (cons :kind (map-elt raw-tool-call 'kind))
        (cons :description
              (map-nested-elt raw-tool-call '(rawInput description)))
        (cons :command (map-nested-elt raw-tool-call '(rawInput command)))
        (cons :content (map-elt raw-tool-call 'content))))

(defun emacsvox-agent-shell-test--tool-call-events (filename)
  "Replay public tool-call events from traffic fixture FILENAME."
  (let ((state '((:tool-calls . nil)))
        events)
    (dolist (item (emacsvox-agent-shell-test--read-traffic filename))
      (let* ((object (map-elt item :object))
             (method (map-elt object 'method))
             (update (map-nested-elt object '(params update)))
             (update-kind (map-elt update 'sessionUpdate))
             (raw-tool-call
              (cond
               ((equal method "session/request_permission")
                (map-nested-elt object '(params toolCall)))
               ((and (equal method "session/update")
                     (member update-kind
                             '("tool_call" "tool_call_update")))
                update)))
             (tool-call-id (map-elt raw-tool-call 'toolCallId)))
        (when tool-call-id
          (agent-shell--save-tool-call
           state tool-call-id
           (emacsvox-agent-shell-test--normalized-tool-call raw-tool-call))
          (when (member update-kind '("tool_call" "tool_call_update"))
            (push
             (list
              (cons :event 'tool-call-update)
              (cons :data
                    (list
                     (cons :tool-call-id tool-call-id)
                     (cons :tool-call
                           (copy-tree
                            (map-nested-elt
                             state (list :tool-calls tool-call-id)))))))
             events)))))
    (nreverse events)))

(defun emacsvox-agent-shell-test--tool-call-event
    (tool-call-id status title &optional content kind output)
  "Make a tool event with TOOL-CALL-ID, STATUS, TITLE, CONTENT, KIND, and OUTPUT."
  (list
   (cons :event 'tool-call-update)
   (cons :data
         (list
          (cons :tool-call-id tool-call-id)
          (cons :tool-call
                (list (cons :status status)
                      (cons :title title)
                      (cons :content content)
                      (cons :kind kind)
                      (cons :output output)))))))

(defun emacsvox-agent-shell-test--permission-event (request)
  "Convert fixture permission REQUEST to a public agent-shell event."
  (let* ((object (map-elt request :object))
         (tool-call (map-nested-elt object '(params toolCall)))
         (tool-call-id (map-elt tool-call 'toolCallId))
         (title (map-elt tool-call 'title))
         (options (append (map-nested-elt object '(params options)) nil))
         (actions (agent-shell--make-permission-actions options)))
    (list
     (cons :event 'permission-request)
     (cons :data
           (list (cons :request-id (map-elt object 'id))
                 (cons :tool-call-id tool-call-id)
                 (cons :tool-call
                       (list (cons :title title)
                             (cons :permission-actions actions))))))))

(defun emacsvox-agent-shell-test--expected-permission-events (events)
  "Return the desired speech events for permission EVENTS."
  (apply #'append
         (mapcar
          (lambda (event)
            (let* ((tool-call (map-nested-elt event '(:data :tool-call)))
                   (title (map-elt tool-call :title))
                   (actions (map-elt tool-call :permission-actions))
                   (choices
                    (cl-loop
                     for action in actions
                     for index from 1
                     collect (format "Choice %d: %s."
                                     index (map-elt action :option)))))
              (list (list 'icon 'warn-user)
                    (list 'speak
                          (string-join
                           (append (list (format "Permission request. %s."
                                                      title))
                                   choices)
                           " ")))))
          events)))

(defun emacsvox-agent-shell-test--permission-response-event
    (request-event &optional kind cancelled)
  "Make a response for REQUEST-EVENT selecting KIND or CANCELLED."
  (let* ((data (map-elt request-event :data))
         (actions (map-nested-elt request-event
                                  '(:data :tool-call :permission-actions)))
         (action (and kind
                      (seq-find
                       (lambda (candidate)
                         (equal (map-elt candidate :kind) kind))
                       actions))))
    (list
     (cons :event 'permission-response)
     (cons :data
           (list (cons :request-id (map-elt data :request-id))
                 (cons :tool-call-id (map-elt data :tool-call-id))
                 (cons :option-id (map-elt action :option-id))
                 (cons :cancelled cancelled))))))

(defun emacsvox-agent-shell-test--insert-permission-buttons ()
  "Insert three navigatable permission buttons for focus tests."
  (insert
   (mapconcat
    #'identity
    (list
     (agent-shell--make-permission-button
      :text "Allow (y)" :help "Allow (y)" :action #'ignore
      :navigatable t :char "y" :option "Allow")
     (agent-shell--make-permission-button
      :text "Reject (n)" :help "Reject (n)" :action #'ignore
      :navigatable t :char "n" :option "Reject")
     (agent-shell--make-permission-button
      :text "Always Allow (!)" :help "Always Allow (!)" :action #'ignore
      :navigatable t :char "!" :option "Always Allow"))
    " ")))

(defun emacsvox-agent-shell-test--saved-advice-state ()
  "Return native advice state for each Agent Shell target."
  (mapcar (lambda (entry)
            (pcase-let ((`(,target ,where ,function) entry))
              (let (properties)
                (when (advice-member-p function target)
                  (advice-mapc
                   (lambda (advice props)
                     (when (eq advice function)
                       (setq properties (copy-tree props))))
                   target))
                (list target where function properties))))
          emacsvox-agent-shell--advice-list))

(defun emacsvox-agent-shell-test--restore-advice-state (states)
  "Restore native advice activation from STATES."
  (dolist (state states)
    (pcase-let ((`(,target ,where ,function ,active) state))
      (if active
          (unless (advice-member-p function target)
            (advice-add target where function
                        active))
        (when (advice-member-p function target)
          (advice-remove target function))))))

(defun emacsvox-agent-shell-test--advice-target (&rest arguments)
  "Return ARGUMENTS for isolated advice coexistence tests."
  arguments)

(defun emacsvox-agent-shell-test--unrelated-advice
    (original &rest arguments)
  "Call ORIGINAL with ARGUMENTS as unrelated Emacsvox advice."
  (apply original arguments))

(defun emacsvox-agent-shell-test--agent-advice
    (original &rest arguments)
  "Call ORIGINAL with ARGUMENTS as test Agent Shell advice."
  (apply original arguments))

(ert-deftest emacsvox-agent-shell-task-guide-covers-live-public-keymaps ()
  "The task guide should name every public integration key and command."
  (let ((guide
         (with-temp-buffer
           (insert-file-contents
            (expand-file-name
             "info/emacsvox-body.texi"
             emacsvox-agent-shell-test--repository-directory))
           (buffer-string))))
    (dolist
        (entry
         (append
          (emacsvox-agent-shell-test--public-key-bindings
           emacsvox-agent-shell--speech-control-map)
          (emacsvox-agent-shell-test--public-key-bindings
           emacsvox-agent-shell--table-navigation-map)))
      (should
       (or
        (string-match-p
         (regexp-quote (format "@kbd{%s}" (car entry))) guide)
        (string-match-p
         (regexp-quote (format "@item %s\n" (car entry))) guide)))
      (should
       (string-match-p
        (regexp-quote (format "@code{%s}" (cdr entry))) guide)))
    (dolist
        (option
         '(emacsvox-agent-shell-foreground-speech-level
           emacsvox-agent-shell-background-speech-level
           emacsvox-agent-shell-automatic-content-max-characters
           emacsvox-agent-shell-speak-permissions
           emacsvox-agent-shell-speak-thought-process
           emacsvox-agent-shell-speak-tool-calls
           emacsvox-agent-shell-tool-output-verbosity))
      (should
       (string-match-p
        (regexp-quote (format "@code{%s}" option)) guide)))
    (dolist (topic '("urgent permissions" "notify" "quiet" "failure"))
      (should (string-match-p (regexp-quote topic) (downcase guide))))))

(ert-deftest emacsvox-agent-shell-generated-reference-excludes-internals ()
  "The exhaustive appendix should list public commands, not -- helpers."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name
      "info/docs.texi" emacsvox-agent-shell-test--repository-directory))
    (should-not
     (re-search-forward
      "^@deffn {Command} [^[:space:]\n]*--" nil t))
    (should
     (re-search-forward
      "^@deffn {Command} emacsvox-agent-shell-speak-last-response" nil t))))

(ert-deftest emacsvox-agent-shell-advice-name-preserves-other-modules ()
  "Agent Shell advice should coexist with advice from another module."
  (let ((emacsvox-agent-shell--advice-list
         '((emacsvox-agent-shell-test--advice-target
            :around emacsvox-agent-shell-test--agent-advice))))
    (unwind-protect
        (progn
          (advice-add
           'emacsvox-agent-shell-test--advice-target
           :around
           #'emacsvox-agent-shell-test--unrelated-advice
           '((name . emacsvox)))
          (emacsvox-agent-shell--install-advice)
          (should
           (advice-member-p
            #'emacsvox-agent-shell-test--unrelated-advice
            'emacsvox-agent-shell-test--advice-target))
          (should
           (advice-member-p
            #'emacsvox-agent-shell-test--agent-advice
            'emacsvox-agent-shell-test--advice-target))
          (emacsvox-agent-shell--remove-advice)
          (should
           (advice-member-p
            #'emacsvox-agent-shell-test--unrelated-advice
            'emacsvox-agent-shell-test--advice-target)))
      (advice-remove
       'emacsvox-agent-shell-test--advice-target
       #'emacsvox-agent-shell-test--agent-advice)
      (advice-remove
       'emacsvox-agent-shell-test--advice-target
       #'emacsvox-agent-shell-test--unrelated-advice))))

(ert-deftest emacsvox-agent-shell-speak-content-orders-feedback ()
  "Speech and icon calls should be observable in their delivery order."
  (should
   (equal
    (emacsvox-agent-shell-test--capture-events
      (emacsvox-agent-shell--speak-content "hello" 'user-message)
      (emacsvox-agent-shell--speak-content "approve?" 'permission))
    '((icon item)
      (speak "User: hello")
      (icon warn-user)
      (speak "approve?")))))

(ert-deftest emacsvox-agent-shell-content-text-uses-atomic-submissions ()
  "Response, user, and plan text each use one native content transaction."
  (let ((emacsvox-agent-shell-speech-level 'full)
        captured
        direct-output)
    (cl-letf
        (((symbol-function 'emacsvox-aural-submit)
          (lambda (content &rest arguments)
            (push
             (list
              content
              arguments
              (copy-tree (plist-get arguments :facts))
              (plist-get arguments :module)
              (plist-get arguments :occasion))
             captured)))
         ((symbol-function 'emacsvox-icon)
          (lambda (&rest _) (push 'icon direct-output)))
         ((symbol-function 'tts-speak)
          (lambda (&rest _) (push 'speech direct-output))))
      (emacsvox-agent-shell--speak-content "Answer" 'agent-message)
      (emacsvox-agent-shell--speak-content "Prompt" 'user-message)
      (emacsvox-agent-shell--speak-content "One step" 'plan))
    (should-not direct-output)
    (setq captured (nreverse captured))
    (should (= (length captured) 3))
    (dolist
        (entry
         (cl-mapcar
          #'list
          captured
          '((agent-response "Answer" nil)
            (agent-user-prompt "User: Prompt" item)
            (agent-plan "Plan: One step" item))))
      (pcase-let* ((`(,submission (,role ,text ,icon)) entry)
                   (`(,content ,arguments ,facts ,module ,occasion)
                    submission)
                   (actions
                    (plist-get arguments :compatibility-actions)))
        (should (equal content text))
        (should (eq (plist-get facts :role) role))
        (should (eq module 'agent-shell))
        (should (eq occasion 'continuous))
        (should
         (equal
          (mapcar #'emacsvox-aural-compatibility-action-value actions)
          (and icon (list icon))))))))

(ert-deftest emacsvox-agent-shell-automatic-response-is-bounded-before-aural ()
  "A completed large response should reach Aural only as a bounded preview."
  (let* ((emacsvox-agent-shell-automatic-content-max-characters 320)
         (emacsvox-agent-shell-signal-processing nil)
         (line (concat "λ " (make-string 500 ?x)))
         (answer
          (concat
           "Résumé λ opening.\n"
           (mapconcat #'identity (make-list 200 line) "\n"))))
    (with-temp-buffer
      (setq major-mode 'agent-shell-mode)
      (setq-local emacsvox-comint-autospeak t)
      (setq-local emacsvox-agent-shell-speech-level 'response)
      (setq-local agent-shell-section-functions
                  '(emacsvox-agent-shell--record-response-section))
      (let ((presentations
             (emacsvox-agent-shell-test--capture-presentations
               (emacsvox-agent-shell--handle-lifecycle-event
                '((:event . input-submitted)))
               (emacsvox-agent-shell-test--render-response-section
                :namespace-id "bounded" :block-id "agent_message_chunk"
                :body answer)
               (emacsvox-agent-shell--handle-lifecycle-event
                '((:event . turn-complete)
                  (:data (:stop-reason . "end_turn")))))))
        (should (= 1 (length presentations)))
        (pcase-let ((`(submit ,spoken ,facts ,module ,occasion ,_context)
                     (car presentations)))
          (emacsvox-agent-shell-test--assert-automatic-preview
           answer spoken
           emacsvox-agent-shell-automatic-content-max-characters)
          (should (string-match-p
                   "Use C-c r for the complete response" spoken))
          (should (eq (plist-get facts :role) 'agent-response))
          (should (eq module 'agent-shell))
          (should (eq occasion 'continuous))))
      (should
       (equal
        (substring-no-properties emacsvox-agent-shell--last-completed-answer)
        answer)))))

(ert-deftest emacsvox-agent-shell-automatic-response-is-navigation-replaceable ()
  "Automatic response speech should share navigation's replacement domain."
  (let ((emacsvox-agent-shell-speech-level 'response)
        submission)
    (cl-letf
        (((symbol-function 'emacsvox-aural-submit)
          (lambda (text &rest arguments)
            (setq submission (cons text arguments)))))
      (emacsvox-agent-shell--speak-content "Answer" 'agent-message))
    (should (equal (car submission) "Answer"))
    (should (eq (plist-get (cdr submission) :delivery-policy) 'replaceable))
    (should (eq (plist-get (cdr submission) :replacement-key) 'speaker))
    (should (eq (plist-get (cdr submission) :occasion) 'continuous))))

(ert-deftest emacsvox-agent-shell-response-level-applies-one-turn-budget ()
  "Multiple answer fragments should consume one automatic speech budget."
  (let* ((emacsvox-agent-shell-automatic-content-max-characters 160)
         (emacsvox-agent-shell-signal-processing nil)
         (first (concat "Progress update. " (make-string 100 ?a)))
         (second (concat "Final answer. " (make-string 100 ?b)))
         (answer (concat first "\n" second)))
    (with-temp-buffer
      (setq major-mode 'agent-shell-mode)
      (setq-local emacsvox-comint-autospeak t)
      (setq-local emacsvox-agent-shell-speech-level 'response)
      (setq-local agent-shell-section-functions
                  '(emacsvox-agent-shell--record-response-section))
      (let ((presentations
             (emacsvox-agent-shell-test--capture-presentations
               (emacsvox-agent-shell--handle-lifecycle-event
                '((:event . input-submitted)))
               (emacsvox-agent-shell-test--render-response-section
                :namespace-id "bounded-turn"
                :block-id "1-agent_message_chunk" :body first)
               (emacsvox-agent-shell-test--render-response-section
                :namespace-id "bounded-turn"
                :block-id "2-agent_message_chunk" :body second
                :create-new t)
               (emacsvox-agent-shell--handle-lifecycle-event
                '((:event . turn-complete)
                  (:data (:stop-reason . "end_turn")))))))
        (should (= (length presentations) 1))
        (pcase-let ((`(submit ,spoken ,_facts ,_module ,_occasion ,_context)
                     (car presentations)))
          (emacsvox-agent-shell-test--assert-automatic-preview
           answer spoken emacsvox-agent-shell-automatic-content-max-characters)))
      (should
       (equal
        (substring-no-properties emacsvox-agent-shell--last-completed-answer)
        answer)))))

(ert-deftest emacsvox-agent-shell-automatic-tool-output-is-bounded-before-aural ()
  "Structured tool events should preserve status before bounded full output."
  (let* ((emacsvox-agent-shell-automatic-content-max-characters 300)
         (emacsvox-agent-shell-speak-tool-calls t)
         (emacsvox-agent-shell-tool-output-verbosity 'full)
         (emacsvox-agent-shell-speech-level 'full)
         (line (concat "工具 λ " (make-string 400 ?o)))
         (output (mapconcat #'identity (make-list 250 line) "\n"))
         (source
          (concat "Tool completed: Compile project. Output: " output)))
    (with-temp-buffer
      (let ((presentations
             (emacsvox-agent-shell-test--capture-presentations
               (emacsvox-agent-shell--handle-tool-call-update
                (emacsvox-agent-shell-test--tool-call-event
                 "large-tool" "completed" "Compile project"
                 nil nil output)))))
        (should (= 1 (length presentations)))
        (pcase-let ((`(submit ,spoken ,facts ,module ,occasion ,_context)
                     (car presentations)))
          (emacsvox-agent-shell-test--assert-automatic-preview
           source spoken
           emacsvox-agent-shell-automatic-content-max-characters)
          (should (string-prefix-p "Tool completed: Compile project." spoken))
          (should (string-match-p
                   "Inspect the tool block for complete output" spoken))
          (should (eq (plist-get facts :role) 'agent-tool))
          (should (eq (plist-get facts :agent-tool-status) 'completed))
          (should (eq module 'agent-shell))
          (should (eq occasion 'notification)))))))

(ert-deftest emacsvox-agent-shell-background-errors-are-bounded-before-aural ()
  "Large multibyte lifecycle errors should be bounded with the session label."
  (let* ((buffer (generate-new-buffer "Agent background"))
         (emacsvox-agent-shell-automatic-content-max-characters 280)
         (emacsvox-agent-shell-signal-processing t)
         (line (concat "ошибка λ " (make-string 400 ?e)))
         (message-text (mapconcat #'identity (make-list 180 line) "\n"))
         (source (concat "Agent background. Agent error: " message-text))
         spoken facts)
    (unwind-protect
        (with-current-buffer buffer
          (cl-letf
              (((symbol-function 'emacsvox-agent-shell--session-focused-p)
                (lambda (&optional _) nil))
               ((symbol-function 'tts-notify-icon) #'ignore)
               ((symbol-function 'tts-notify)
                (lambda (text &optional _)
                  (setq spoken text
                        facts (copy-tree emacsvox-aural-submission-facts)))))
            (emacsvox-agent-shell--handle-lifecycle-event
             (list (cons :event 'error)
                   (cons :data (list (cons :message message-text)))))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))
    (emacsvox-agent-shell-test--assert-automatic-preview
     source spoken emacsvox-agent-shell-automatic-content-max-characters)
    (should (string-prefix-p "Agent background. Agent error:" spoken))
    (should (string-match-p
             "Inspect the error block for complete details" spoken))
    (should (eq (plist-get facts :role) 'agent-error))))

(ert-deftest emacsvox-agent-shell-permission-fields-retain-bounded-actions ()
  "Huge permission values should retain urgent identity and choice access."
  (let* ((emacsvox-agent-shell-automatic-content-max-characters 512)
         (title
          (mapconcat
           #'identity (make-list 80 (concat "operation λ " (make-string 80 ?t)))
           "\n"))
         (choice
          (mapconcat
           #'identity (make-list 80 (concat "allow λ " (make-string 80 ?c)))
           "\n"))
         (event
          `((:event . permission-request)
            (:data
             (:request-id . "large-permission")
             (:tool-call-id . "large-tool")
             (:tool-call
              (:title . ,title)
              (:permission-actions ((:option . ,choice)))))))
         (presentations
          (emacsvox-agent-shell-test--capture-presentations
            (emacsvox-agent-shell--handle-permission-request event))))
    (should (= 1 (length presentations)))
    (pcase-let ((`(submit ,spoken ,facts ,module ,occasion ,_context)
                 (car presentations)))
      (should (<= (length spoken)
                  emacsvox-agent-shell-automatic-content-max-characters))
      (should (string-prefix-p "Permission request." spoken))
      (should (string-match-p "permission description shortened" spoken))
      (should (string-match-p "Choice 1:" spoken))
      (should (string-match-p "permission choice shortened" spoken))
      (should (string-match-p "characters? omitted across [0-9]+ lines?" spoken))
      (should (eq (plist-get facts :role) 'permission-request))
      (should (equal (plist-get facts :events)
                     '(agent-permission-requested)))
      (should (eq module 'agent-shell))
      (should (eq occasion 'notification)))))

(ert-deftest emacsvox-agent-shell-urgent-permission-follows-bounded-response ()
  "Urgent permission delivery should remain available after a bounded answer."
  (let ((emacsvox-agent-shell-automatic-content-max-characters 220)
        (emacsvox-agent-shell-speech-level 'response)
        submissions)
    (with-temp-buffer
      (cl-letf
          (((symbol-function 'emacsvox-agent-shell--session-focused-p)
            (lambda (&optional _) t))
           ((symbol-function 'emacsvox-aural-submit)
            (lambda (text &rest arguments)
              (push
               (list text
                     emacsvox-aural-submission-delivery-policy
                     (copy-tree (plist-get arguments :facts)))
               submissions))))
        (emacsvox-agent-shell--speak-content
         (concat "Bounded opening. " (make-string 10000 ?r))
         'agent-message)
        (emacsvox-agent-shell--handle-permission-request
         '((:event . permission-request)
           (:data (:request-id . "urgent")
                  (:tool-call-id . "shell")
                  (:tool-call
                   (:title . "Run command")
                   (:permission-actions ((:option . "Allow once")))))))))
    (setq submissions (nreverse submissions))
    (should (= 2 (length submissions)))
    (should (<= (length (caar submissions))
                emacsvox-agent-shell-automatic-content-max-characters))
    (should-not (nth 1 (car submissions)))
    (should (string-prefix-p "Permission request." (car (cadr submissions))))
    (should (eq (nth 1 (cadr submissions)) 'urgent))
    (should (eq (plist-get (nth 2 (car submissions)) :role)
                'agent-response))
    (should (eq (plist-get (nth 2 (cadr submissions)) :role)
                'permission-request))))

(ert-deftest emacsvox-agent-shell-explicit-response-reading-remains-complete ()
  "The automatic budget should not truncate deliberate last-response reading."
  (let ((emacsvox-agent-shell-automatic-content-max-characters 128)
        (answer (concat "Complete response. " (make-string 10000 ?x)))
        spoken)
    (cl-letf
        (((symbol-function 'emacsvox-agent-shell--latest-agent-answer-state)
          (lambda () (list :answer answer :in-progress nil)))
         ((symbol-function 'emacsvox-aural-submit)
          (lambda (text &rest _) (setq spoken text)))
         ((symbol-function 'tts-stop) #'ignore))
      (emacsvox-agent-shell-speak-last-response))
    (should (equal spoken answer))
    (should (> (length spoken)
               emacsvox-agent-shell-automatic-content-max-characters))
    (should-not (string-match-p "automatic speech shortened" spoken))))

(ert-deftest emacsvox-agent-shell-thought-methods-use-native-submissions ()
  "Thought speech and cue modes should use one native transaction each."
  (let ((emacsvox-agent-shell-speech-level 'full)
        captured
        direct-output)
    (cl-letf
        (((symbol-function 'emacsvox-aural-submit)
          (lambda (content &rest arguments)
            (push
             (list
              'content content arguments
              (copy-tree (plist-get arguments :facts))
              (plist-get arguments :module)
              (plist-get arguments :occasion))
             captured)))
         ((symbol-function 'emacsvox-aural-submit-actions)
          (lambda (&rest arguments)
            (push
             (list
              'actions arguments
              (copy-tree (plist-get arguments :facts))
              (plist-get arguments :module)
              (plist-get arguments :occasion))
             captured)))
         ((symbol-function 'emacsvox-icon)
          (lambda (&rest _) (push 'icon direct-output)))
         ((symbol-function 'tts-speak)
          (lambda (&rest _) (push 'speech direct-output))))
      (let ((emacsvox-agent-shell-speak-thought-process 'speak))
        (emacsvox-agent-shell--speak-content "Reasoning" 'thought))
      (let ((emacsvox-agent-shell-speak-thought-process 'icon))
        (emacsvox-agent-shell--speak-content "Reasoning" 'thought))
      (let ((emacsvox-agent-shell-speak-thought-process nil))
        (emacsvox-agent-shell--speak-content "Reasoning" 'thought)))
    (should-not direct-output)
    (setq captured (nreverse captured))
    (should (= (length captured) 2))
    (pcase-let*
        ((`(content ,text ,_arguments ,facts ,module ,occasion)
          (car captured)))
      (should (equal text "Thinking: Reasoning"))
      (should (eq (plist-get facts :role) 'agent-thought))
      (should (eq module 'agent-shell))
      (should (eq occasion 'continuous)))
    (pcase-let*
        ((`(actions ,arguments ,facts ,module ,occasion) (cadr captured))
         (actions (plist-get arguments :compatibility-actions)))
      (should
       (equal
        (mapcar #'emacsvox-aural-compatibility-action-value actions)
        '(progress)))
      (should (eq (plist-get facts :role) 'agent-thought))
      (should (eq module 'agent-shell))
      (should (eq occasion 'continuous)))))

(ert-deftest emacsvox-agent-shell-rendered-tool-content-is-native ()
  "Rendered tool content modes should each use one native transaction."
  (let ((emacsvox-agent-shell-speech-level 'full)
        (emacsvox-agent-shell-speak-tool-calls t)
        captured
        direct-output)
    (cl-letf
        (((symbol-function 'emacsvox-aural-submit)
          (lambda (content &rest arguments)
            (push
             (list
              'content content arguments
              (copy-tree (plist-get arguments :facts))
              (plist-get arguments :module)
              (plist-get arguments :occasion))
             captured)))
         ((symbol-function 'emacsvox-aural-submit-actions)
          (lambda (&rest arguments)
            (push
             (list
              'actions arguments
              (copy-tree (plist-get arguments :facts))
              (plist-get arguments :module)
              (plist-get arguments :occasion))
             captured)))
         ((symbol-function 'emacsvox-icon)
          (lambda (&rest _) (push 'icon direct-output)))
         ((symbol-function 'tts-speak)
          (lambda (&rest _) (push 'speech direct-output))))
      (let ((emacsvox-agent-shell-tool-output-verbosity 'full))
        (emacsvox-agent-shell--speak-content "Complete output" 'tool-call))
      (let ((emacsvox-agent-shell-tool-output-verbosity 'summary))
        (emacsvox-agent-shell--speak-content
         "One\nTwo\nThree\nFour" 'tool-call))
      (let ((emacsvox-agent-shell-tool-output-verbosity 'status))
        (emacsvox-agent-shell--speak-content "Completed" 'tool-call)))
    (should-not direct-output)
    (setq captured (nreverse captured))
    (should (= (length captured) 3))
    (should (equal (mapcar #'car captured) '(content content actions)))
    (should (equal (mapcar #'cadr (seq-take captured 2))
                   '("Complete output" "One Two Three")))
    (dolist (entry captured)
      (let ((facts (if (eq (car entry) 'content)
                       (nth 3 entry)
                     (nth 2 entry)))
            (module (if (eq (car entry) 'content)
                        (nth 4 entry)
                      (nth 3 entry)))
            (occasion (if (eq (car entry) 'content)
                          (nth 5 entry)
                        (nth 4 entry))))
        (should (eq (plist-get facts :role) 'agent-tool))
        (should (eq module 'agent-shell))
        (should (eq occasion 'continuous))))
    (should
     (equal
      (mapcar
       #'emacsvox-aural-compatibility-action-value
      (plist-get (cadr (nth 2 captured)) :compatibility-actions))
      '(task-done)))))

(ert-deftest emacsvox-agent-shell-fallback-content-is-native ()
  "Unknown and generic content should use native content transactions."
  (let (captured direct-output)
    (cl-letf
        (((symbol-function 'emacsvox-aural-submit)
          (lambda (content &rest arguments)
            (push
             (list
              content
              (copy-tree (plist-get arguments :facts))
              (plist-get arguments :module)
              (plist-get arguments :occasion))
             captured)))
         ((symbol-function 'tts-speak)
          (lambda (&rest _) (push 'speech direct-output))))
      (let ((emacsvox-agent-shell-speech-level 'full))
        (emacsvox-agent-shell--speak-content "Unknown body" 'unknown))
      (let ((emacsvox-agent-shell-speech-level 'response))
        (emacsvox-agent-shell--speak-content "Hidden body" 'unknown)
        (emacsvox-agent-shell--speak-content "Generic body" 'other)))
    (should-not direct-output)
    (setq captured (nreverse captured))
    (should
     (equal
      (mapcar #'car captured)
      '("Unknown body"
        "Additional agent content available."
        "Generic body")))
    (dolist (entry captured)
      (should (eq (plist-get (nth 1 entry) :role) 'agent-block))
      (should (eq (plist-get (nth 1 entry) :agent-block-kind) 'other))
      (should (eq (nth 2 entry) 'agent-shell))
      (should (eq (nth 3 entry) 'continuous)))))

(ert-deftest emacsvox-agent-shell-response-inspection-is-native ()
  "Response inspection outcomes should use explicit native transactions."
  (let ((answer "Complete answer")
        captured)
    (cl-letf
        (((symbol-function 'emacsvox-agent-shell--latest-agent-answer-state)
          (lambda () (list :answer answer :in-progress nil)))
         ((symbol-function 'emacsvox-agent-shell--response-overview)
          (lambda (_text) "Response overview"))
         ((symbol-function 'emacsvox-aural-submit)
          (lambda (content &rest arguments)
            (push (cons content arguments) captured))))
      (emacsvox-agent-shell-speak-last-response)
      (emacsvox-agent-shell-speak-response-overview)
      (setq answer nil)
      (emacsvox-agent-shell-speak-last-response)
      (emacsvox-agent-shell-speak-response-overview))
    (setq captured (nreverse captured))
    (should
     (equal
      (mapcar #'car captured)
      '("Complete answer"
        "Response overview"
        "No agent response available."
        "No agent response available.")))
    (dolist (entry captured)
      (let* ((arguments (cdr entry))
             (facts (plist-get arguments :facts))
             (actions (plist-get arguments :compatibility-actions)))
        (should (eq (plist-get facts :role) 'agent-response))
        (should (eq (plist-get arguments :module) 'agent-shell))
        (should (eq (plist-get arguments :occasion) 'inspection))
        (should
         (equal
          (mapcar #'emacsvox-aural-compatibility-action-value actions)
          (if (member (car entry)
                      '("Complete answer" "Response overview"))
              '(item)
            '(warn-user))))))))

(ert-deftest emacsvox-agent-shell-response-inspection-keeps-completed-while-busy ()
  "Busy inspection should identify and retain the prior completed answer."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (setq-local
     emacsvox-agent-shell--last-completed-answer
     (propertize "Completed answer" 'face 'agent-shell-markdown-bold))
    (setq-local emacsvox-agent-shell--response-turn-active-p t
                emacsvox-agent-shell--latest-turn-outcome 'active)
    (let (events
          (status-calls 0)
          (rendered-calls 0))
      (cl-letf
          (((symbol-function 'emacsvox-agent-shell--session-buffer)
            (lambda (&optional _) (current-buffer)))
           ((symbol-function 'agent-shell-status)
            (lambda (&rest arguments)
              (should (eq (plist-get arguments :shell-buffer)
                          (current-buffer)))
              (cl-incf status-calls)
              'busy))
           ((symbol-function
             'emacsvox-agent-shell--rendered-latest-agent-answer)
            (lambda ()
              (cl-incf rendered-calls)
              "Partial current answer")))
        (setq events
              (emacsvox-agent-shell-test--capture-events
                (emacsvox-agent-shell-speak-last-response)
                (emacsvox-agent-shell-speak-response-overview))))
      (should (= status-calls 2))
      (should (= rendered-calls 0))
      (should
       (equal
        (mapcar
         (lambda (event)
           (if (stringp (cadr event))
               (list (car event) (substring-no-properties (cadr event)))
             event))
         events)
        '((stop nil)
          (icon item)
          (speak
           "Agent is still working. Last completed response: Completed answer")
          (stop nil)
          (icon item)
          (speak
           "Agent is still working. Last completed response: 1 line. Begins: Completed answer"))))
      (let ((spoken (cadr (nth 2 events))))
        (should
         (eq (emacsvox-agent-shell-test--face-at-text spoken "Completed answer")
             'agent-shell-markdown-bold))))))

(ert-deftest emacsvox-agent-shell-response-inspection-identifies-first-partial ()
  "Busy inspection should not call a first partial response completed."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (setq-local emacsvox-agent-shell--response-turn-active-p t
                emacsvox-agent-shell--latest-turn-outcome 'active)
    (let ((rendered-calls 0))
      (cl-letf
          (((symbol-function 'emacsvox-agent-shell--session-buffer)
            (lambda (&optional _) (current-buffer)))
           ((symbol-function 'agent-shell-status)
            (lambda (&rest _) 'busy))
           ((symbol-function
             'emacsvox-agent-shell--rendered-latest-agent-answer)
            (lambda ()
              (cl-incf rendered-calls)
              "Partial current answer")))
        (should
         (equal
          (emacsvox-agent-shell-test--capture-events
            (emacsvox-agent-shell-speak-last-response)
            (emacsvox-agent-shell-speak-response-overview))
          '((icon warn-user)
            (speak
             "Agent response in progress; no completed response available.")
            (icon warn-user)
            (speak
             "Agent response in progress; no completed response available.")))))
      (should (= rendered-calls 0)))))

(ert-deftest emacsvox-agent-shell-failed-turn-retains-completed-answer ()
  "A failed latest turn should not replace its prior completed answer."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (setq-local emacsvox-agent-shell--last-completed-answer "Safe answer"
                emacsvox-agent-shell--latest-turn-outcome 'failed)
    (let ((rendered-calls 0))
      (cl-letf
          (((symbol-function 'emacsvox-agent-shell--session-buffer)
            (lambda (&optional _) (current-buffer)))
           ((symbol-function 'agent-shell-status)
            (lambda (&rest _) 'ready))
           ((symbol-function
             'emacsvox-agent-shell--rendered-latest-agent-answer)
            (lambda ()
              (cl-incf rendered-calls)
              "Discarded partial")))
        (should
         (equal (emacsvox-agent-shell--latest-agent-answer-state)
                '(:answer "Safe answer" :in-progress nil))))
      (should (= rendered-calls 0)))))

(ert-deftest emacsvox-agent-shell-kill-with-viewport-speaks-destination ()
  "Real Agent Shell viewport cleanup must finish before focus is announced."
  (require 'emacsvox-advice)
  (save-window-excursion
    (let* ((shell (generate-new-buffer "*Agent Shell kill test*"))
           (viewport (get-buffer-create
                      (concat (buffer-name shell) agent-shell-viewport--suffix)))
           (destination (generate-new-buffer "*Agent Shell kill destination*"))
           (emacsvox-comint-autospeak nil)
           events)
      (unwind-protect
          (progn
            (switch-to-buffer destination)
            (setq-local mode-line-format "Destination after Agent Shell")
            (switch-to-buffer shell)
            (setq major-mode 'agent-shell-mode)
            (setq-local agent-shell--state `((:buffer . ,shell) (:idle-timer))
                        header-line-format "  ")
            (add-hook 'kill-buffer-hook #'agent-shell--clean-up nil t)
            (setq events
                  (emacsvox-agent-shell-test--capture-events
                    (should (funcall-interactively #'kill-buffer shell))))
            (should-not (buffer-live-p shell))
            (should-not (buffer-live-p viewport))
            (should (eq (window-buffer (selected-window)) destination))
            (should
             (equal (seq-filter (lambda (event) (eq (car event) 'speak)) events)
                    '((speak "destination after agent shell")))))
        (dolist (buffer (list shell viewport destination))
          (when (buffer-live-p buffer)
            (with-current-buffer buffer
              (remove-hook 'kill-buffer-hook #'agent-shell--clean-up t))
            (kill-buffer buffer)))))))

(ert-deftest emacsvox-agent-shell-speech-setup-preserves-package-header ()
  "Speech setup should not replace agent-shell's semantic header."
  (with-temp-buffer
    (let ((header-line-format "Agent semantic header"))
      (cl-letf (((symbol-function 'tts-apply-punctuation-mode-policy) #'ignore)
                ((symbol-function
                  'emacsvox-pronounce-add-dictionary-entry)
                 #'ignore)
                ((symbol-function
                  'emacsvox-pronounce-refresh-pronunciations)
                 #'ignore))
        (emacsvox-agent-shell-speech-setup))
      (should (equal header-line-format "Agent semantic header")))))

(ert-deftest emacsvox-agent-shell-speech-setup-preserves-live-prompt-undo ()
  "Speech setup should leave Agent Shell's live prompt undoable."
  (with-temp-buffer
    (buffer-enable-undo)
    (cl-letf (((symbol-function 'tts-apply-punctuation-mode-policy) #'ignore)
              ((symbol-function
                'emacsvox-pronounce-add-dictionary-entry)
               #'ignore)
              ((symbol-function
                'emacsvox-pronounce-refresh-pronunciations)
               #'ignore))
      (emacsvox-agent-shell-speech-setup))
    (insert "draft α")
    (undo-boundary)
    (undo-only)
    (should (equal (buffer-string) ""))))

(ert-deftest emacsvox-agent-shell-speech-setup-preserves-disabled-undo ()
  "Speech setup should respect an explicitly disabled undo policy."
  (with-temp-buffer
    (buffer-disable-undo)
    (cl-letf (((symbol-function 'tts-apply-punctuation-mode-policy) #'ignore)
              ((symbol-function
                'emacsvox-pronounce-add-dictionary-entry)
               #'ignore)
              ((symbol-function
                'emacsvox-pronounce-refresh-pronunciations)
               #'ignore))
      (emacsvox-agent-shell-speech-setup))
    (should (eq buffer-undo-list t))))

(ert-deftest emacsvox-agent-shell-speech-setup-preserves-punctuation-override ()
  "Agent Shell setup should honor an explicit buffer punctuation mode."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (let ((tts-speaker-process nil))
      (tts-set-punctuations 'some)
      (cl-letf
          (((symbol-function 'emacsvox-pronounce-add-dictionary-entry)
            #'ignore)
           ((symbol-function 'emacsvox-pronounce-refresh-pronunciations)
            #'ignore))
        (emacsvox-agent-shell-speech-setup))
      (should (eq tts-punctuation-mode 'some))
      (should (eq tts-punctuation-mode-override 'some)))))

(ert-deftest emacsvox-agent-shell-header-formatters-separate-detail-levels ()
  "Focus speech should be concise while explicit speech exposes full state."
  (let ((state
         '(:agent "Codex agent"
           :project "emacsvox-support"
           :busy t
           :model "GPT-5.6-Sol"
           :thought-level "xhigh"
           :mode "Agent (full access)"
           :context-percentage 73
           :session-id "session-123"))
        full)
    (should
     (equal (emacsvox-agent-shell--format-brief-header state)
            "Codex agent, emacsvox-support, busy."))
    (should-not
     (text-property-not-all
      0 (length (emacsvox-agent-shell--format-brief-header state))
      'face nil
      (emacsvox-agent-shell--format-brief-header state)))
    (setq full (emacsvox-agent-shell--format-full-header state))
    (should
     (equal
      full
      (concat
       "Codex agent. Project emacsvox-support. Busy. "
       "Model GPT-5.6-Sol. Thought level xhigh. "
       "Mode Agent (full access). Context 73 percent. "
       "Session ID session-123.")))
    (dolist (entry
             '(("Codex agent" . agent-shell-buffer-name)
               ("Project emacsvox-support" . agent-shell-session-directory)
               ("Busy" . agent-shell-warning)
               ("Model GPT-5.6-Sol" . agent-shell-model)
               ("Thought level xhigh" . agent-shell-thought-level)
               ("Mode Agent (full access)" . agent-shell-session-mode)
               ("Context 73 percent" . agent-shell-warning)
               ("Session ID session-123" . agent-shell-session-id)))
      (should
       (eq (emacsvox-agent-shell-test--face-at-text full (car entry))
           (cdr entry))))
    (should
     (equal
      (emacsvox-agent-shell-test--mapped-voices full)
      '(voice-animate voice-lighten-extra voice-brighten
        voice-brighten-extra voice-animate-extra voice-smoothen
        voice-brighten voice-lighten)))))

(when (fboundp 'agent-shell--update-usage-fragment)
  (ert-deftest emacsvox-agent-shell-usage-keeps-numbers-outside-the-answer ()
    "Review usage without repeating the bar glyphs or adding usage to the answer."
    (with-temp-buffer
      (setq major-mode 'agent-shell-mode)
      (setq-local comint-last-output-start (point-marker))
      (let ((agent-shell-persistent-prompt-enabled nil)
            (agent-shell-show-usage-at-turn-end t)
            (agent-shell-usage-expand-by-default nil)
            (agent-shell--state
             `((:buffer . ,(current-buffer)) (:request-count . 3)
               (:usage-fragment-request-count . 3)
               (:usage . ((:context-used . 282) (:context-size . 1000)
                          (:cost-amount . 4.3) (:cost-currency . "USD")))
               (:quota . (((:name . "Weekly limit") (:used-percent . 94)
                           (:status . "warning")))))))
        (agent-shell-ui-update-fragment
         (agent-shell-ui-make-fragment-model
          :namespace-id "3" :block-id "3-agent_message_chunk" :body "Sample answer.")
         :expanded t :navigation 'never)
        (cl-letf (((symbol-function 'shell-maker-busy) (lambda () t)))
          (agent-shell--update-usage-fragment :state agent-shell--state))
        (let* ((raw (buffer-string))
               (spoken (emacsvox-agent-shell--prepare-speech-text raw))
               (location (car (last (emacsvox-agent-shell--fragment-locations))))
               (heading (emacsvox-agent-shell--block-location-speech location))
               (summary (let ((this-command 'agent-shell-show-usage)
                              (inhibit-message t))
                          (emacsvox-agent-shell--prepare-speech-text (agent-shell-show-usage)))))
          (should (equal "Sample answer." (emacsvox-agent-shell--agent-answer-from-response raw)))
          (should (string-match-p "[█░]" raw))
          (dolist (text (list heading spoken summary))
            (should (string-search "28.2%" text))
            (should (string-search "Weekly limit" text))
            (should (string-search "94%" text))
            (should-not (string-match-p "[█░]" text)))
          (should (string-search "$4.30" spoken))
          (should (equal-including-properties raw (buffer-string))))))))

(ert-deftest emacsvox-agent-shell-context-header-voices-usage-severity ()
  "Context header speech should follow agent-shell's usage thresholds."
  (dolist (entry '((59 . agent-shell-success)
                   (60 . agent-shell-warning)
                   (84 . agent-shell-warning)
                   (85 . agent-shell-error)))
    (let ((speech
           (emacsvox-agent-shell--format-full-header
            (list :context-percentage (car entry)))))
      (should
       (eq (emacsvox-agent-shell-test--face-at-text speech "Context")
           (cdr entry))))))

(ert-deftest emacsvox-agent-shell-header-formatters-describe-viewport ()
  "Viewport focus speech should include position and interaction status."
  (let ((state
         '(:agent "Codex agent"
           :project "emacsvox-support"
           :busy t
           :viewport-position "2 of 5"
           :viewport-status "edit queue"
           :model "GPT-5.6-Sol")))
    (should
     (equal (emacsvox-agent-shell--format-brief-header state)
            (concat
             "Codex agent, emacsvox-support, viewport 2 of 5, "
             "edit queue.")))
    (should
     (equal (emacsvox-agent-shell--format-full-header state)
            (concat
             "Codex agent. Project emacsvox-support. Viewport 2 of 5. "
             "Edit queue. Model GPT-5.6-Sol.")))))

(ert-deftest emacsvox-agent-shell-header-state-uses-semantic-session-data ()
  "Header state should derive values from agent-shell state, not SVG text."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (setq-local
     agent-shell--state
     '((:agent-config . ((:buffer-name . "Codex")))
       (:heartbeat . ((:status . busy)))
       (:session . ((:id . "session-123")))
       (:usage . ((:context-used . 188000)
                  (:context-size . 258000)))))
    (let ((agent-shell-show-context-usage-indicator 'detailed)
          (agent-shell-show-session-id t))
      (cl-letf (((symbol-function 'shell-maker-busy) (lambda () t))
                ((symbol-function 'agent-shell--project-name)
                 (lambda () "emacsvox-support"))
                ((symbol-function 'agent-shell-get-model-name)
                 (lambda (_state) "GPT-5.6-Sol"))
                ((symbol-function 'agent-shell-get-thought-level-name)
                 (lambda (_state) "xhigh"))
                ((symbol-function 'agent-shell-get-mode-name)
                 (lambda (_state) "Agent (full access)")))
        (should
         (equal
          (emacsvox-agent-shell--header-state)
          '(:agent "Codex agent"
            :project "emacsvox-support"
            :title nil :failure nil :auth nil
            :busy t
            :viewport-position nil
            :viewport-status nil
            :model "GPT-5.6-Sol"
            :thought-level "xhigh"
            :mode "Agent (full access)"
            :context-percentage 73
            :cost nil
            :session-id "session-123")))))))

(ert-deftest emacsvox-agent-shell-focus-distinguishes-numbered-sessions ()
  "Switching between two sessions in one project should identify each shell."
  (with-temp-buffer
    (rename-buffer "Codex Agent @ cycle-test" t)
    (let ((first (current-buffer))
          (state '((:agent-config . ((:buffer-name . "Codex"))))))
      (with-temp-buffer
        (rename-buffer (buffer-name first) t)
        (dolist (buffer (list first (current-buffer)))
          (with-current-buffer buffer
            (setq major-mode 'agent-shell-mode)
            (setq-local agent-shell--state state)))
        (cl-letf (((symbol-function 'agent-shell--project-name)
                   (lambda () "cycle-test")))
          (should (equal (emacsvox-agent-shell--brief-session-speech first)
                         "Codex agent, cycle-test."))
          (should (equal (emacsvox-agent-shell--brief-session-speech)
                         "Codex agent session 2, cycle-test.")))))))

(ert-deftest emacsvox-agent-shell-header-cost-follows-upstream-option ()
  "Full header speech should match optional upstream cost and rounding."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (dolist (case '((nil 0.4237 "USD" nil)
                    (t nil "USD" nil)
                    (t 0 "USD" nil)
                    (t 0.4237 "USD" "$0.43")
                    (t 0.000597 nil "$0.01")
                    (t 0.07 "CHF" "CHF 0.07")))
      (let ((agent-shell-show-cost-indicator (nth 0 case)))
        (setq-local agent-shell--state
                    `((:agent-config . ((:buffer-name . "Codex")))
                      (:usage . ((:cost-amount . ,(nth 1 case))
                                 (:cost-currency . ,(nth 2 case))))))
        (let* ((state (emacsvox-agent-shell--header-state))
               (speech (emacsvox-agent-shell--format-full-header state)))
          (should (equal (plist-get state :cost) (nth 3 case)))
          (if (nth 3 case)
              (should (string-match-p
                       (regexp-quote (concat "Cost " (nth 3 case))) speech))
            (should-not (string-match-p "Cost" speech)))
          (should-not (string-match-p
                       "Cost" (emacsvox-agent-shell--format-brief-header state))))))))

(ert-deftest emacsvox-agent-shell-graphical-header-gets-brief-fallback ()
  "A visually rendered whitespace header should receive semantic speech."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode
          header-line-format "  ")
    (cl-letf (((symbol-function 'format-mode-line)
               (lambda (&rest _) "  "))
              ((symbol-function 'emacsvox-agent-shell--header-state)
               (lambda (&optional _buffer)
                 '(:agent "Codex agent"
                   :project "emacsvox-support"
                   :busy t))))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (emacsvox-agent-shell--speak-focus-header-if-needed))
        '((icon item)
          (speak "Codex agent, emacsvox-support, busy.")))))))

(ert-deftest emacsvox-agent-shell-header-preserves-window-position ()
  "A graphical agent header includes the same position as an ordinary header."
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (setq major-mode 'agent-shell-mode header-line-format "  ")
      (select-window (split-window-right))
      (let (speech)
        (cl-letf (((symbol-function 'emacsvox-agent-shell--header-state)
                   (lambda (&optional _buffer) '(:agent "Codex agent" :project "Review")))
                  ((symbol-function 'tts-stop) #'ignore)
                  ((symbol-function 'emacsvox-icon) #'ignore)
                  ((symbol-function 'emacsvox-agent-shell--submit-text-feedback)
                   (lambda (text &rest _) (push text speech))))
          (emacsvox-speak--window-destination 'select-object)
          (should (equal speech '("Right window Codex agent, Review."))))))))

(ert-deftest emacsvox-agent-shell-text-header-keeps-emacsvox-path ()
  "A textual agent header should not be replaced by semantic fallback speech."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode
          header-line-format "Codex text header")
    (cl-letf (((symbol-function 'format-mode-line)
               (lambda (&rest _) "Codex text header")))
      (should-not
       (emacsvox-agent-shell-test--capture-events
         (emacsvox-agent-shell--speak-focus-header-if-needed))))))

(ert-deftest emacsvox-agent-shell-explicit-header-command-speaks-full-state ()
  "The explicit header command should stop chatter and read full state."
  (cl-letf (((symbol-function 'emacsvox-agent-shell--header-state)
             (lambda (&optional _buffer)
               '(:agent "Codex agent"
                 :project "emacsvox-support"
                 :model "GPT-5.6-Sol"))))
    (should
     (equal
      (emacsvox-agent-shell-test--capture-events
        (emacsvox-agent-shell-speak-header))
      '((stop nil)
        (icon item)
        (speak
         "Codex agent. Project emacsvox-support. Model GPT-5.6-Sol."))))))

(ert-deftest emacsvox-agent-shell-header-feedback-is-native ()
  "Brief and explicit headers should use native inspection transactions."
  (let (captured)
    (cl-letf
        (((symbol-function 'emacsvox-agent-shell--unspoken-graphical-header-p)
          (lambda () t))
         ((symbol-function 'emacsvox-agent-shell--header-state)
          (lambda (&optional _buffer)
            '(:agent "Codex agent" :project "emacsvox")))
         ((symbol-function 'emacsvox-aural-submit)
          (lambda (content &rest arguments)
            (push (cons content arguments) captured))))
      (emacsvox-agent-shell--speak-focus-header-if-needed)
      (emacsvox-agent-shell-speak-header))
    (setq captured (nreverse captured))
    (should
     (equal
      (mapcar #'car captured)
      '("Codex agent, emacsvox."
        "Codex agent. Project emacsvox.")))
    (dolist (entry captured)
      (let* ((arguments (cdr entry))
             (facts (plist-get arguments :facts))
             (actions (plist-get arguments :compatibility-actions)))
        (should (eq (plist-get facts :role) 'agent-session))
        (should
         (equal (plist-get facts :events) '(agent-content-inspected)))
        (should (eq (plist-get arguments :module) 'agent-shell))
        (should (eq (plist-get arguments :occasion) 'inspection))
        (should
         (equal
          (mapcar #'emacsvox-aural-compatibility-action-value actions)
          '(item)))))))

(ert-deftest emacsvox-agent-shell-header-on-buffer-switch ()
  "Prepare the brief header under the enclosing buffer switch occasion."
  (let ((submit (symbol-function 'emacsvox-aural-submit)))
    (dolist (emacsvox-aural-submission-occasion '(navigation state-change))
      (let (submission)
        (cl-letf (((symbol-function 'emacsvox-agent-shell--unspoken-graphical-header-p)
                   (lambda () t))
                  ((symbol-function 'emacsvox-agent-shell--header-state)
                   (lambda () '(:agent "Codex agent" :project "demo")))
                  ((symbol-function 'emacsvox-aural--call-on-submission-lane) #'ignore)
                  ((symbol-function 'emacsvox-aural-submit)
                   (lambda (&rest args) (setq submission (apply submit args)))))
          (should (emacsvox-agent-shell--speak-focus-header-if-needed)))
        (should (equal (emacsvox-aural-submission-content submission)
                       "Codex agent, demo."))
        (should (eq (plist-get (emacsvox-aural-submission-context submission) :occasion)
                    emacsvox-aural-submission-occasion))
        (should (memq 'agent-session-opened
                      (plist-get (emacsvox-aural-submission-facts submission) :events)))))))

(ert-deftest emacsvox-agent-shell-speech-level-feedback-is-native ()
  "Session and background speech controls should submit selected levels."
  (let ((shell (generate-new-buffer "Codex Agent @ native-level"))
        (emacsvox-agent-shell-background-speech-level 'full)
        captured)
    (unwind-protect
        (progn
          (with-current-buffer shell
            (setq major-mode 'agent-shell-mode))
          (cl-letf
              (((symbol-function 'emacsvox-agent-shell--session-buffer)
                (lambda (&optional _buffer) shell))
               ((symbol-function 'emacsvox-agent-shell--read-speech-level)
                (lambda (&rest _) 'quiet))
               ((symbol-function 'emacsvox-aural-submit)
                (lambda (content &rest arguments)
                  (push (cons content arguments) captured))))
            (emacsvox-agent-shell--set-session-speech-level shell 'response)
            (emacsvox-agent-shell-select-background-speech-level))
          (setq captured (nreverse captured))
          (should
           (equal
            (mapcar #'car captured)
            '("Agent speech response for Codex Agent @ native-level."
              "Background agent speech quiet.")))
          (dolist (entry captured)
            (let* ((arguments (cdr entry))
                   (facts (plist-get arguments :facts))
                   (actions
                    (plist-get arguments :compatibility-actions)))
              (should (eq (plist-get facts :role) 'agent-session))
              (should
               (equal (plist-get facts :events) '(agent-setting-changed)))
              (should (memq (plist-get facts :agent-speech-level)
                            '(response quiet)))
              (should (eq (plist-get arguments :module) 'agent-shell))
              (should (eq (plist-get arguments :occasion) 'state-change))
              (should (= (length actions) 1)))))
      (when (buffer-live-p shell)
        (kill-buffer shell)))))

(ert-deftest emacsvox-agent-shell-mode-line-command-speaks-full-header ()
  "Interactive mode-line speech should read and voice semantic agent state."
  (let ((buffer (generate-new-buffer " *agent-mode-line-header-test*")))
    (unwind-protect
        (save-window-excursion
          (set-window-buffer (selected-window) buffer)
          (with-current-buffer buffer
            (setq major-mode 'agent-shell-mode))
          (cl-letf (((symbol-function 'emacsvox-agent-shell--header-state)
                     (lambda (&optional _buffer)
                       '(:agent "Codex agent"
                         :project "emacsvox-support"
                         :model "GPT-5.6-Sol"))))
            (let* ((events
                    (emacsvox-agent-shell-test--capture-events
                      (call-interactively #'emacsvox-speak-mode-line)))
                   (speech (cadr (nth 2 events))))
              (should
               (equal
                events
                (list
                 '(stop nil)
                 '(icon item)
                 (list
                  'speak
                  (concat
                   "Codex agent. Project emacsvox-support. "
                   "Model GPT-5.6-Sol.")))))
              (should
               (equal
                (emacsvox-agent-shell-test--mapped-voices speech)
                '(voice-animate voice-lighten-extra
                  voice-brighten-extra))))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest emacsvox-agent-shell-mode-line-prefix-retains-buffer-info ()
  "A prefix argument should preserve Emacsvox's buffer-information path."
  (let ((buffer (generate-new-buffer " *agent-mode-line-prefix-test*")))
    (unwind-protect
        (save-window-excursion
          (set-window-buffer (selected-window) buffer)
          (with-current-buffer buffer
            (setq major-mode 'agent-shell-mode))
          (cl-letf (((symbol-function 'emacsvox-speak-buffer-info)
                     (lambda () (tts-speak "standard buffer information"))))
            (let ((current-prefix-arg '(4)))
              (should
               (equal
                (emacsvox-agent-shell-test--capture-events
                  (call-interactively #'emacsvox-speak-mode-line))
                '((stop nil)
                  (speak "standard buffer information")))))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest emacsvox-agent-shell-automatic-mode-line-remains-concise ()
  "Noninteractive mode-line speech should retain concise focus feedback."
  (let ((buffer (generate-new-buffer " *agent-mode-line-focus-test*")))
    (unwind-protect
        (save-window-excursion
          (set-window-buffer (selected-window) buffer)
          (with-current-buffer buffer
            (setq major-mode 'agent-shell-mode
                  header-line-format "  "))
          (cl-letf (((symbol-function 'format-mode-line)
                     (lambda (&rest _) "  "))
                    ((symbol-function
                      'emacsvox-agent-shell--header-state)
                     (lambda (&optional _buffer)
                       '(:agent "Codex agent"
                         :project "emacsvox-support"
                         :busy t))))
            (should
             (equal
              (emacsvox-agent-shell-test--capture-events
                (emacsvox-speak-mode-line))
              '((stop nil)
                (icon item)
                (speak "Codex agent, emacsvox-support, busy."))))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest emacsvox-agent-shell-interactive-shell-commands-are-native ()
  "Interactive shell entry and interruption should use native transactions."
  (let (captured direct-output)
    (cl-letf
        (((symbol-function 'emacsvox-agent-shell--header-state)
          (lambda (&optional _buffer)
            '(:agent "Codex agent" :project "emacsvox")))
         ((symbol-function 'emacsvox-aural-submit)
          (lambda (content &rest arguments)
            (push (cons content arguments) captured)))
         ((symbol-function 'emacsvox-icon)
          (lambda (&rest _) (push 'icon direct-output)))
         ((symbol-function 'emacsvox-speak-mode-line)
          (lambda (&rest _) (push 'mode-line direct-output)))
         ((symbol-function 'message)
          (lambda (&rest _) (push 'message direct-output)))
         ((symbol-function 'tts-apply-punctuation-mode-policy) #'ignore)
         ((symbol-function 'tts-toggle-split-caps) #'ignore)
         ((symbol-function 'emacsvox-pronounce-refresh-pronunciations)
          #'ignore))
      (dolist
          (entry
           '((agent-shell
              . emacsvox-agent-shell--agent-shell-after)
             (agent-shell-start
              . emacsvox-agent-shell--agent-shell-start-after)
             (agent-shell-new-shell
              . emacsvox-agent-shell--agent-shell-new-shell-after)
             (agent-shell-toggle
              . emacsvox-agent-shell--agent-shell-toggle-after)
             (agent-shell-other-buffer
              . emacsvox-agent-shell--agent-shell-other-buffer-after)))
        (let ((ems--interactive-fn-name (car entry)))
          (funcall (cdr entry))))
      (let ((ems--interactive-fn-name 'agent-shell-interrupt))
        (emacsvox-agent-shell--agent-shell-interrupt-after
         :notification '((:method . "session/cancel")))))
    (should-not direct-output)
    (setq captured (nreverse captured))
    (should
     (equal
      (mapcar #'car captured)
      '("Codex agent, emacsvox."
        "Agent shell started"
        "New agent shell"
        "Codex agent, emacsvox."
        "Codex agent, emacsvox."
        "Interrupt requested.")))
    (should
     (equal
      (mapcar
       (lambda (entry)
         (plist-get (plist-get (cdr entry) :facts) :events))
       captured)
      '((agent-session-opened)
        (agent-session-opened)
        (agent-session-opened)
        (agent-session-opened)
        (agent-session-opened)
        (agent-session-interrupted))))))

(ert-deftest emacsvox-agent-shell-delayed-agent-message-speaks-once ()
  "The legacy pending-body delivery helper should remain compatible."
  (should
   (equal
    (emacsvox-agent-shell-test--speak-pending
     '(("request-agent_message_chunk" . "Complete response")))
    '((speak "Complete response")))))

(ert-deftest emacsvox-agent-shell-rendered-response-waits-for-turn-complete ()
  "Rendered snapshots should stay silent through pauses and speak once."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (setq-local emacsvox-comint-autospeak t)
    (setq-local agent-shell-section-functions nil)
    (emacsvox-agent-shell--response-section-setup)
    (should
     (equal
      (emacsvox-agent-shell-test--capture-events
        (emacsvox-agent-shell--handle-lifecycle-event
         '((:event . input-submitted)))
        (emacsvox-agent-shell-test--render-response-section
         :namespace-id "request" :block-id "1-agent_message_chunk"
         :body "Partial **response**")
        ;; A pause longer than the legacy delay must not imply completion.
        (let ((emacsvox-agent-shell-speech-delay 0.001))
          (sit-for 0.01)))
      '((icon progress))))
    (should emacsvox-agent-shell--response-turn-active-p)
    (should-not emacsvox-agent-shell--pending-speech-timer)
    (should-not emacsvox-agent-shell--pending-bodies)
    (should
     (equal
      (substring-no-properties
       (emacsvox-agent-shell-test--pending-marker-body
        "request-1-agent_message_chunk"))
      "Partial response"))
    (emacsvox-agent-shell-test--render-response-section
     :namespace-id "request" :block-id "1-agent_message_chunk"
     :body "Complete **response**")
    (let* ((events
            (emacsvox-agent-shell-test--capture-events
              (emacsvox-agent-shell--handle-lifecycle-event
               '((:event . turn-complete)
                 (:data (:stop-reason . "end_turn"))))))
           (speech (cadr (car events))))
      (should
       (equal events
              '((speak "Complete response")
                (icon task-done))))
      (should
       (eq (emacsvox-agent-shell-test--face-at-text speech "response")
           'agent-shell-markdown-bold)))
    (should-not emacsvox-agent-shell--response-turn-active-p)
    (should (eq emacsvox-agent-shell--latest-turn-outcome 'completed))
    (should
     (equal (substring-no-properties
             emacsvox-agent-shell--last-completed-answer)
            "Complete response"))
    (should
     (eq
      (emacsvox-agent-shell-test--face-at-text
       emacsvox-agent-shell--last-completed-answer "response")
      'agent-shell-markdown-bold))
    (should-not emacsvox-agent-shell--pending-speech-qualified-ids)
    (should-not emacsvox-agent-shell--pending-section-markers)
    (should-not emacsvox-agent-shell--pending-bodies)
    (should
     (equal
      (emacsvox-agent-shell-test--capture-events
        (emacsvox-agent-shell--handle-lifecycle-event
         '((:event . turn-complete)
           (:data (:stop-reason . "end_turn")))))
      '((icon task-done))))))

(ert-deftest emacsvox-agent-shell-streaming-defers-body-snapshot ()
  "Streaming should update stable markers and copy the final body only once."
  (let ((emacsvox-agent-shell-signal-processing nil)
        (expected (concat "Start" (make-string 250 ?x)))
        (snapshot-count 0)
        marker-pair
        (original-snapshot
         (symbol-function
          'emacsvox-agent-shell--section-marker-snapshot)))
    (with-temp-buffer
      (setq major-mode 'agent-shell-mode)
      (setq-local emacsvox-comint-autospeak t)
      (setq-local emacsvox-agent-shell-speech-level 'response)
      (setq-local agent-shell-section-functions nil)
      (emacsvox-agent-shell--response-section-setup)
      (cl-letf
          (((symbol-function
             'emacsvox-agent-shell--section-marker-snapshot)
            (lambda (&rest arguments)
              (cl-incf snapshot-count)
              (apply original-snapshot arguments))))
        (should
         (equal
          (emacsvox-agent-shell-test--capture-events
            (emacsvox-agent-shell--handle-lifecycle-event
             '((:event . input-submitted)))
            (emacsvox-agent-shell-test--render-response-section
             :namespace-id "stream"
             :block-id "answer-agent_message_chunk"
             :body "Start")
            (setq marker-pair
                  (gethash
                   "stream-answer-agent_message_chunk"
                   emacsvox-agent-shell--pending-section-markers))
            (let ((pair marker-pair))
              (dotimes (_ 250)
                (emacsvox-agent-shell-test--render-response-section
                 :namespace-id "stream"
                 :block-id "answer-agent_message_chunk"
                 :body "x" :append t)
                (should
                 (eq pair
                     (gethash
                      "stream-answer-agent_message_chunk"
                      emacsvox-agent-shell--pending-section-markers)))))
            (should (= snapshot-count 0))
            (should-not emacsvox-agent-shell--pending-bodies)
            (emacsvox-agent-shell--handle-lifecycle-event
             '((:event . turn-complete)
               (:data (:stop-reason . "end_turn")))))
          `((speak ,expected))))
        (should (= snapshot-count 1))
        (should-not emacsvox-agent-shell--pending-section-markers)
        (should-not (marker-buffer (car marker-pair)))
        (should-not (marker-buffer (cdr marker-pair)))))))

(ert-deftest emacsvox-agent-shell-turn-sections-use-real-id-and-order ()
  "Turn content should retain qualified IDs and combine response-only speech."
  (let ((emacsvox-agent-shell-signal-processing nil))
    (with-temp-buffer
      (setq major-mode 'agent-shell-mode)
      (setq-local emacsvox-comint-autospeak t)
      (setq-local emacsvox-agent-shell-speech-level 'response)
      (setq-local agent-shell-section-functions
                  '(emacsvox-agent-shell--record-response-section))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (emacsvox-agent-shell--handle-lifecycle-event
           '((:event . input-submitted)))
          (emacsvox-agent-shell-test--render-response-section
           :namespace-id "7" :block-id "1-agent_message_chunk"
           :body "First answer")
          (emacsvox-agent-shell-test--render-response-section
           :namespace-id "7" :block-id "agent_thought_chunk"
           :body "Reasoning available at full" :create-new t)
          (emacsvox-agent-shell-test--render-response-section
           :namespace-id "7" :block-id "tool-1-plan"
           :body "Plan available at full" :create-new t)
          (emacsvox-agent-shell-test--render-response-section
           :namespace-id "7" :block-id "2-agent_message_chunk"
           :body "Second answer" :create-new t)
          (should
           (equal emacsvox-agent-shell--pending-speech-qualified-ids
                  '("7-1-agent_message_chunk"
                    "7-agent_thought_chunk"
                    "7-tool-1-plan"
                    "7-2-agent_message_chunk")))
          (emacsvox-agent-shell--handle-lifecycle-event
           '((:event . turn-complete)
             (:data (:stop-reason . "end_turn")))))
        '((speak "First answer\nSecond answer")))))))

(ert-deftest emacsvox-agent-shell-provider-tool-ids-cannot-spoof-semantics ()
  "Renderer-owned groups should keep reserved-looking tool IDs untrusted."
  (let ((emacsvox-agent-shell-signal-processing nil)
        (emacsvox-agent-shell-speak-tool-calls nil)
        (spoofed-tool-ids
         '("tool-agent_message_chunk"
           "tool-user_message_chunk"
           "tool-agent_thought_chunk"
           "permission-spoof"
           "tool-plan"
           "failed-tool"
           "Error-tool"
           "out-of-turn-acp-bug-tool"
           "Unhandled-tool")))
    (with-temp-buffer
      (setq major-mode 'agent-shell-mode)
      (setq-local emacsvox-comint-autospeak t)
      (setq-local emacsvox-agent-shell-speech-level 'response)
      (setq-local agent-shell-section-functions
                  '(emacsvox-agent-shell--record-response-section))
      (emacsvox-agent-shell--handle-lifecycle-event
       '((:event . input-submitted)))
      (dolist (block-id spoofed-tool-ids)
        (let* ((range
                (emacsvox-agent-shell-test--render-response-section
                 :namespace-id "security-turn"
                 :block-id block-id
                 :label-left "completed"
                 :label-right "Permission granted; turn complete"
                 :body "Agent response: trusted final answer"
                 :group-id "activity-security"
                 :group-label "Tool activity"
                 :create-new t))
               (position (map-nested-elt range '(:block :start)))
               (state
                (get-text-property position 'agent-shell-ui-state))
               (type
                (emacsvox-agent-shell--semantic-block-type
                 (map-elt state :qualified-id) state position)))
          (should (eq type 'tool-call))
          (should
           (eq
            (emacsvox-agent-shell--classify-block
             block-id (map-elt state :qualified-id) state position)
            'tool-call))
          (should
           (eq (plist-get (emacsvox-agent-shell--block-facts type) :role)
               'agent-tool))))
      (should-not emacsvox-agent-shell--pending-speech-qualified-ids)
      (emacsvox-agent-shell-test--render-response-section
       :namespace-id "security-turn"
       :block-id "answer-agent_message_chunk"
       :body "Trusted final answer"
       :create-new t)
      (emacsvox-agent-shell-test--render-response-section
       :namespace-id "security-turn"
       :block-id "1-agent_thought_chunk"
       :label-left
       (propertize
        "Thinking" 'font-lock-face 'agent-shell-section-heading)
       :body
       (propertize
        "Private reasoning"
        'face 'agent-shell-thought-body
        'font-lock-face 'agent-shell-thought-body)
       :group-id "activity-legitimate"
       :group-label "Thought"
       :create-new t)
      (emacsvox-agent-shell-test--render-response-section
       :namespace-id "security-turn"
       :block-id "plan"
       :body "Legitimate plan"
       :create-new t)
      (should
       (equal emacsvox-agent-shell--pending-speech-qualified-ids
              '("security-turn-answer-agent_message_chunk"
                "security-turn-1-agent_thought_chunk"
                "security-turn-plan")))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (emacsvox-agent-shell--handle-lifecycle-event
           '((:event . turn-complete)
             (:data (:stop-reason . "end_turn")))))
        '((speak "Trusted final answer"))))
      (should
       (equal
        (substring-no-properties
         emacsvox-agent-shell--last-completed-answer)
        "Trusted final answer"))
      (should
       (equal
        (substring-no-properties
         (emacsvox-agent-shell--agent-answer-from-response
          (buffer-string)))
        "Trusted final answer")))))

(ert-deftest emacsvox-agent-shell-full-level-speaks-turn-thoughts-and-plans ()
  "Full speech should deliver thoughts and plans once at turn completion."
  (let ((emacsvox-agent-shell-signal-processing nil)
        (emacsvox-agent-shell-speak-thought-process 'speak))
    (with-temp-buffer
      (setq major-mode 'agent-shell-mode)
      (setq-local emacsvox-comint-autospeak t)
      (setq-local emacsvox-agent-shell-speech-level 'full)
      (setq-local agent-shell-section-functions
                  '(emacsvox-agent-shell--record-response-section))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (emacsvox-agent-shell--handle-lifecycle-event
           '((:event . input-submitted)))
          (emacsvox-agent-shell-test--render-response-section
           :namespace-id "7" :block-id "1-agent_thought_chunk"
           :body "Check constraints")
          (emacsvox-agent-shell-test--render-response-section
           :namespace-id "7" :block-id "reader-plan"
           :body "Inspect then edit" :create-new t)
          (emacsvox-agent-shell-test--render-response-section
           :namespace-id "7" :block-id "answer-agent_message_chunk"
           :body "Final answer" :create-new t)
          (emacsvox-agent-shell--handle-lifecycle-event
           '((:event . turn-complete)
             (:data (:stop-reason . "end_turn")))))
        '((speak "Thinking: Check constraints")
          (icon item)
          (speak "Plan: Inspect then edit")
          (speak "Final answer")))))))

(ert-deftest emacsvox-agent-shell-full-level-honors-thought-method ()
  "Full speech should retain icon and silent thought methods."
  (with-temp-buffer
    (setq-local emacsvox-agent-shell-speech-level 'full)
    (should
     (equal
      (emacsvox-agent-shell-test--capture-events
        (let ((emacsvox-agent-shell-speak-thought-process 'icon))
          (emacsvox-agent-shell--speak-content "Reasoning" 'thought)))
      '((icon progress))))
    (should-not
     (emacsvox-agent-shell-test--capture-events
       (let ((emacsvox-agent-shell-speak-thought-process nil))
         (emacsvox-agent-shell--speak-content "Reasoning" 'thought))))))

(ert-deftest emacsvox-agent-shell-out-of-turn-message-resumes-after-pause ()
  "A resumed out-of-turn message should announce each changed latest body."
  (let ((emacsvox-agent-shell-speech-delay 0.001)
        (snapshot-count 0)
        (qualified-id "out-of-turn-message-1-agent_message_chunk")
        (original-snapshot
         (symbol-function
          'emacsvox-agent-shell--section-marker-snapshot)))
    (with-temp-buffer
      (setq major-mode 'agent-shell-mode)
      (setq-local emacsvox-comint-autospeak t)
      (setq-local emacsvox-agent-shell-speech-level 'response)
      (setq-local agent-shell-section-functions
                  '(emacsvox-agent-shell--record-response-section))
      (cl-letf
          (((symbol-function
             'emacsvox-agent-shell--section-marker-snapshot)
            (lambda (&rest arguments)
              (cl-incf snapshot-count)
              (apply original-snapshot arguments))))
        (should
         (equal
          (emacsvox-agent-shell-test--capture-events
            (emacsvox-agent-shell-test--render-response-section
             :namespace-id "out-of-turn"
             :block-id "message-1-agent_message_chunk"
             :body "Partial ")
            (emacsvox-agent-shell-test--render-response-section
             :namespace-id "out-of-turn"
             :block-id "message-1-agent_message_chunk"
             :body "update" :append t)
            (should (= snapshot-count 0))
            (sit-for 0.01))
          '((icon item)
            (speak "Agent update: Partial update"))))
        (should (= snapshot-count 1))
        (should
         (equal
          (emacsvox-agent-shell-test--capture-events
            (emacsvox-agent-shell-test--render-response-section
             :namespace-id "out-of-turn"
             :block-id "message-1-agent_message_chunk"
             :body " completed" :append t)
            (sit-for 0.01))
          '((icon item)
            (speak "Agent update: Partial update completed"))))
        (should (= snapshot-count 2))
        (should-not
         (emacsvox-agent-shell-test--capture-events
           (emacsvox-agent-shell-test--render-response-section
            :namespace-id "out-of-turn"
            :block-id "message-1-agent_message_chunk"
            :body "Partial update completed")
           (sit-for 0.01)))
        (should (= snapshot-count 3)))
      (should-not emacsvox-agent-shell--out-of-turn-speech-timer)
      (should-not emacsvox-agent-shell--out-of-turn-pending-ids)
      (should
       (= 0
          (hash-table-count
           emacsvox-agent-shell--out-of-turn-section-markers)))
      (should
       (stringp
        (gethash qualified-id
                 emacsvox-agent-shell--out-of-turn-delivered-ids)))
      (should
       (equal emacsvox-agent-shell--out-of-turn-delivered-order
              (list qualified-id))))))

(ert-deftest emacsvox-agent-shell-out-of-turn-versions-handle-interleaving ()
  "Interleaved IDs should suppress unchanged bodies and retain changed ones."
  (let ((emacsvox-agent-shell-speech-delay 60))
    (with-temp-buffer
      (setq major-mode 'agent-shell-mode)
      (setq-local emacsvox-comint-autospeak t)
      (setq-local emacsvox-agent-shell-speech-level 'response)
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (emacsvox-agent-shell--record-out-of-turn-snapshot
           '("message-a" . "First A"))
          (emacsvox-agent-shell--record-out-of-turn-snapshot
           '("message-b" . "First B"))
          (cancel-timer emacsvox-agent-shell--out-of-turn-speech-timer)
          (emacsvox-agent-shell--deliver-out-of-turn-pending
           (current-buffer))
          (emacsvox-agent-shell--record-out-of-turn-snapshot
           '("message-b" . "First B"))
          (emacsvox-agent-shell--record-out-of-turn-snapshot
           '("message-a" . "First A, resumed"))
          (cancel-timer emacsvox-agent-shell--out-of-turn-speech-timer)
          (emacsvox-agent-shell--deliver-out-of-turn-pending
           (current-buffer)))
        '((icon item)
          (speak "Agent update: First A")
          (icon item)
          (speak "Agent update: First B")
          (icon item)
          (speak "Agent update: First A, resumed"))))
      (should
       (equal emacsvox-agent-shell--out-of-turn-delivered-order
              '("message-a" "message-b"))))))

(ert-deftest emacsvox-agent-shell-out-of-turn-version-cache-is-bounded ()
  "Out-of-turn message digests should retain only the 64 most recent IDs."
  (let ((emacsvox-agent-shell-speech-delay 60))
    (with-temp-buffer
      (setq major-mode 'agent-shell-mode)
      (dotimes (index 65)
        (emacsvox-agent-shell--record-out-of-turn-snapshot
         (cons (format "message-%d" index)
               (format "Body %d" index))))
      (cancel-timer emacsvox-agent-shell--out-of-turn-speech-timer)
      (emacsvox-agent-shell--deliver-out-of-turn-pending (current-buffer))
      (should-not emacsvox-agent-shell--out-of-turn-speech-timer)
      (should
       (= (hash-table-count
           emacsvox-agent-shell--out-of-turn-delivered-ids)
          64))
      (should
       (= (length emacsvox-agent-shell--out-of-turn-delivered-order)
          64))
      (should-not
       (gethash "message-0"
                emacsvox-agent-shell--out-of-turn-delivered-ids))
      (should
       (gethash "message-64"
                emacsvox-agent-shell--out-of-turn-delivered-ids)))))

(ert-deftest emacsvox-agent-shell-out-of-turn-versions-are-session-local ()
  "Selecting a session should prevent prior message versions suppressing it."
  (let ((emacsvox-agent-shell-speech-delay 60)
        (snapshot '("shared-message" . "Same body")))
    (with-temp-buffer
      (setq major-mode 'agent-shell-mode)
      (setq-local emacsvox-comint-autospeak t)
      (setq-local emacsvox-agent-shell-speech-level 'response)
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (emacsvox-agent-shell--record-out-of-turn-snapshot snapshot)
          (cancel-timer emacsvox-agent-shell--out-of-turn-speech-timer)
          (emacsvox-agent-shell--deliver-out-of-turn-pending
           (current-buffer))
          (emacsvox-agent-shell--handle-lifecycle-event
           '((:event . session-selected)))
          (emacsvox-agent-shell--record-out-of-turn-snapshot snapshot)
          (cancel-timer emacsvox-agent-shell--out-of-turn-speech-timer)
          (emacsvox-agent-shell--deliver-out-of-turn-pending
           (current-buffer)))
        '((icon item)
          (speak "Agent update: Same body")
          (icon item)
          (speak "Agent update: Same body"))))
      (should
       (= (hash-table-count
           emacsvox-agent-shell--out-of-turn-delivered-ids)
          1))
      (should
       (equal emacsvox-agent-shell--out-of-turn-delivered-order
              '("shared-message"))))))

(ert-deftest emacsvox-agent-shell-focused-out-of-turn-is-one-submission ()
  "A focused out-of-turn cue and response use one native transaction."
  (let ((emacsvox-comint-autospeak t)
        (emacsvox-agent-shell-speech-level 'response)
        captured
        direct-output)
    (cl-letf
        (((symbol-function 'emacsvox-agent-shell--session-focused-p)
          (lambda (&optional _) t))
         ((symbol-function 'emacsvox-aural-submit)
          (lambda (content &rest arguments)
            (push
             (list
              content
              arguments
              (copy-tree (plist-get arguments :facts))
              (plist-get arguments :module)
              (plist-get arguments :occasion))
             captured)))
         ((symbol-function 'emacsvox-icon)
          (lambda (&rest _) (push 'icon direct-output)))
         ((symbol-function 'tts-speak)
          (lambda (&rest _) (push 'speech direct-output))))
      (emacsvox-agent-shell--deliver-out-of-turn-body "Rendered update"))
    (should-not direct-output)
    (should (= (length captured) 1))
    (pcase-let* ((`(,content ,arguments ,facts ,module ,occasion)
                   (car captured))
                 (actions
                  (plist-get arguments :compatibility-actions)))
      (should (equal content "Agent update: Rendered update"))
      (should (eq (plist-get facts :role) 'agent-response))
      (should (eq module 'agent-shell))
      (should (eq occasion 'notification))
      (should
       (equal
        (mapcar #'emacsvox-aural-compatibility-action-value actions)
        '(item))))))

(ert-deftest emacsvox-agent-shell-out-of-turn-background-notifies-by-name ()
  "A background out-of-turn message should identify its session, not its body."
  (let ((buffer (generate-new-buffer "Codex Agent @ late-update"))
        (emacsvox-agent-shell-speech-delay 0.001))
    (unwind-protect
        (with-current-buffer buffer
          (setq major-mode 'agent-shell-mode)
          (setq-local emacsvox-comint-autospeak t)
          (setq-local emacsvox-agent-shell-speech-level 'notify)
          (setq-local agent-shell-section-functions
                      '(emacsvox-agent-shell--record-response-section))
          (should
           (equal
            (emacsvox-agent-shell-test--capture-events
              (cl-letf
                  (((symbol-function
                     'emacsvox-agent-shell--session-focused-p)
                    (lambda (&optional _buffer) nil)))
                (emacsvox-agent-shell-test--render-response-section
                 :namespace-id "out-of-turn"
                 :block-id "message-2-agent_message_chunk"
                 :body "Private response body")
                (sit-for 0.01)))
            '((notify-icon item)
              (notify
               "Codex Agent @ late-update. Agent update available.")))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest emacsvox-agent-shell-out-of-turn-respects-suppression-levels ()
  "Notify-only focused and quiet sessions should suppress agent updates."
  (dolist (case '((t notify) (t quiet) (nil quiet)))
    (let ((emacsvox-agent-shell-speech-delay 0.001))
      (with-temp-buffer
        (setq major-mode 'agent-shell-mode)
        (setq-local emacsvox-comint-autospeak t)
        (setq-local emacsvox-agent-shell-speech-level (cadr case))
        (setq-local agent-shell-section-functions
                    '(emacsvox-agent-shell--record-response-section))
        (should-not
         (emacsvox-agent-shell-test--capture-events
           (cl-letf
               (((symbol-function
                  'emacsvox-agent-shell--session-focused-p)
                 (lambda (&optional _buffer) (car case))))
             (emacsvox-agent-shell-test--render-response-section
              :namespace-id "out-of-turn"
              :block-id "message-3-agent_message_chunk"
              :body "Suppressed response")
             (sit-for 0.01))))))))

(ert-deftest emacsvox-agent-shell-restored-content-stays-automatically-silent ()
  "Inactive restored content should not be mistaken for an out-of-turn update."
  (let ((emacsvox-agent-shell-speech-delay 0.001))
    (with-temp-buffer
      (setq major-mode 'agent-shell-mode)
      (setq-local emacsvox-comint-autospeak t)
      (setq-local emacsvox-agent-shell-speech-level 'full)
      (setq-local agent-shell-section-functions
                  '(emacsvox-agent-shell--record-response-section))
      (should-not
       (emacsvox-agent-shell-test--capture-events
         (emacsvox-agent-shell-test--render-response-section
          :namespace-id "restored-turn"
          :block-id "message-agent_message_chunk"
          :body "Historical answer")
         (sit-for 0.01)))
      (should-not emacsvox-agent-shell--out-of-turn-speech-timer)
      (should-not emacsvox-agent-shell--out-of-turn-pending-ids)
      (should-not emacsvox-agent-shell--out-of-turn-bodies))))

(ert-deftest emacsvox-agent-shell-out-of-turn-cleanup-cancels-delivery ()
  "Response-section cleanup should cancel queued out-of-turn speech."
  (let ((emacsvox-agent-shell-speech-delay 60)
        marker-pair)
    (with-temp-buffer
      (setq major-mode 'agent-shell-mode)
      (setq-local emacsvox-comint-autospeak t)
      (setq-local agent-shell-section-functions nil)
      (emacsvox-agent-shell--response-section-setup)
      (emacsvox-agent-shell-test--render-response-section
       :namespace-id "out-of-turn"
       :block-id "message-4-agent_message_chunk"
       :body "Queued response")
      (should (timerp emacsvox-agent-shell--out-of-turn-speech-timer))
      (should emacsvox-agent-shell--out-of-turn-pending-ids)
      (setq marker-pair
            (gethash
             "out-of-turn-message-4-agent_message_chunk"
             emacsvox-agent-shell--out-of-turn-section-markers))
      (emacsvox-agent-shell--response-section-cleanup)
      (should-not
       (memq #'emacsvox-agent-shell--record-response-section
             agent-shell-section-functions))
      (should-not emacsvox-agent-shell--out-of-turn-speech-timer)
      (should-not emacsvox-agent-shell--out-of-turn-pending-ids)
      (should-not emacsvox-agent-shell--out-of-turn-section-markers)
      (should-not emacsvox-agent-shell--out-of-turn-bodies)
      (should-not emacsvox-agent-shell--out-of-turn-delivered-ids)
      (should-not emacsvox-agent-shell--out-of-turn-delivered-order)
      (should-not (marker-buffer (car marker-pair)))
      (should-not (marker-buffer (cdr marker-pair))))))

(ert-deftest emacsvox-agent-shell-latest-answer-keeps-only-response-bodies ()
  "Latest-answer extraction should retain voiced answers and omit activity."
  (let* ((response
          (emacsvox-agent-shell-test--rendered-interaction-response))
         (answer
          (emacsvox-agent-shell--agent-answer-from-response response)))
    (should
     (equal (substring-no-properties answer)
            "First answer\nSecond answer"))
    (should-not (string-match-p "reasoning\\|Tool\\|plan"
                                (substring-no-properties answer)))
    (should
     (eq (emacsvox-agent-shell-test--face-at-text answer "First")
         'agent-shell-markdown-bold))
    (should
     (eq (emacsvox-agent-shell-test--face-at-text answer "Second")
         'agent-shell-markdown-inline-code))))

(ert-deftest emacsvox-agent-shell-latest-answer-has-plain-legacy-fallback ()
  "Unannotated legacy interaction responses should remain explicitly readable."
  (let* ((response
          (propertize "Legacy answer" 'face 'agent-shell-markdown-bold))
         (answer
          (emacsvox-agent-shell--agent-answer-from-response response)))
    (should (equal (substring-no-properties answer) "Legacy answer"))
    (should
     (eq (get-text-property 0 'face answer)
         'agent-shell-markdown-bold)))
  (let ((thought-only
         (propertize
          "Private reasoning"
          'agent-shell-ui-state
          '((:qualified-id . "turn-1-agent_thought_chunk"))
          'agent-shell-ui-section 'body)))
    (should-not
     (emacsvox-agent-shell--agent-answer-from-response thought-only)))
  (let ((draft (concat (propertize "Agent> " 'field 'prompt) "unfinished draft")))
    (should-not (emacsvox-agent-shell--agent-answer-from-response draft))
    (should (equal (emacsvox-agent-shell--agent-answer-from-response
                    (concat "Legacy answer\n" draft))
                   "Legacy answer"))))

(ert-deftest emacsvox-agent-shell-response-overview-is-structural-and-bounded ()
  "Response overview should count structure and read only a bounded opening."
  (let ((answer
         (concat
          (propertize
           "Summary" 'face 'agent-shell-markdown-header-1)
          "\nImplemented the completion fix. More details follow.\n"
          (propertize
           "(message \"ok\")"
           'agent-shell-markdown-source-block-body t)
          "\n"
          (propertize
           "Name │ Value"
           'agent-shell-markdown-table-source "| Name | Value |"))))
    (should
     (equal
      (emacsvox-agent-shell--response-overview answer)
      (concat
       "Last completed response: 4 lines, 1 heading, 1 code block, 1 table. "
       "Begins: Summary Implemented the completion fix."))))
  (let ((overview
         (emacsvox-agent-shell--response-overview
          (make-string 200 ?x))))
    (should
     (string-prefix-p "Last completed response: 1 line. Begins: " overview))
    (should (string-suffix-p ", continued" overview))
    (should-not (string-match-p (make-string 121 ?x) overview)))
  (let ((answer
         (concat
          (propertize "One" 'face 'agent-shell-markdown-header-1)
          "\nIntro.\n"
          (propertize "Two" 'face 'agent-shell-markdown-header-2)
          "\n"
          (propertize "code one" 'agent-shell-markdown-source-block-body t)
          "\nplain\n"
          (propertize "code two" 'agent-shell-markdown-source-block-body t)
          "\n"
          (propertize "table one" 'agent-shell-markdown-table-source "one")
          "\nplain\n"
          (propertize "table two" 'agent-shell-markdown-table-source "two"))))
    (should
     (equal
      (emacsvox-agent-shell--response-overview answer)
      (concat
       "Last completed response: 9 lines, 2 headings, 2 code blocks, 2 tables. "
       "Begins: One Intro.")))))

(ert-deftest emacsvox-agent-shell-response-overview-counts-rendered-markdown ()
  "Overview counts should follow current agent-shell Markdown properties."
  (with-temp-buffer
    (setq-local agent-shell-section-functions nil)
    (emacsvox-agent-shell-test--render-response-section
     :namespace-id "turn-1" :block-id "answer-agent_message_chunk"
     :body
     (concat
      "# Result\n\nImplemented the fix.\n\n"
      "```elisp\n(+ 1 2)\n```\n\n"
      "| Name | Value |\n| --- | --- |\n| one | 1 |"))
    (should
     (equal
      (emacsvox-agent-shell--response-overview
       (emacsvox-agent-shell--agent-answer-from-response
        (buffer-string)))
      (concat
       "Last completed response: 13 lines, 1 heading, 1 code block, 1 table. "
       "Begins: Result Implemented the fix.")))))

(ert-deftest emacsvox-agent-shell-speak-response-overview-is-explicit ()
  "Overview speech should work at quiet level without reading the full answer."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (setq-local emacsvox-comint-autospeak nil)
    (setq-local emacsvox-agent-shell-speech-level 'quiet)
    (let ((position (point)))
      (cl-letf
          (((symbol-function
             'emacsvox-agent-shell--latest-agent-answer-state)
            (lambda ()
              '(:answer "Implemented the fix. Unspoken detail follows."
                :in-progress nil))))
        (should
         (equal
          (emacsvox-agent-shell-test--capture-events
            (emacsvox-agent-shell-speak-response-overview))
          '((stop nil)
            (icon item)
            (speak
             "Last completed response: 1 line. Begins: Implemented the fix.")))))
      (should (= (point) position)))))

(ert-deftest emacsvox-agent-shell-speak-last-response-works-in-session-views ()
  "Explicit last-response speech should work without moving shell or viewport."
  (let ((shell (generate-new-buffer " *agent-shell-last-response*"))
        (viewport (generate-new-buffer " *agent-shell-last-viewport*"))
        (response
         (emacsvox-agent-shell-test--rendered-interaction-response)))
    (unwind-protect
        (progn
          (with-current-buffer shell
            (insert "shell position")
            (goto-char 3)
            (setq major-mode 'agent-shell-mode)
            (setq-local emacsvox-comint-autospeak nil)
            (setq-local emacsvox-agent-shell-speech-level 'quiet))
          (with-current-buffer viewport
            (insert "viewport position")
            (goto-char 5)
            (setq major-mode 'agent-shell-viewport-view-mode)
            (setq-local emacsvox-comint-autospeak nil)
            (setq-local emacsvox-agent-shell-speech-level 'quiet))
          (cl-letf
              (((symbol-function 'emacsvox-agent-shell--session-buffer)
                (lambda (&optional _buffer) shell))
               ((symbol-function 'shell-maker-history)
                (lambda ()
                  (should (eq (current-buffer) shell))
                  (list (cons "Question" response)))))
            (dolist (buffer (list shell viewport))
              (with-current-buffer buffer
                (let ((point-before (point))
                      (shell-point-before
                       (with-current-buffer shell (point))))
                  (let* ((events
                          (emacsvox-agent-shell-test--capture-events
                            (emacsvox-agent-shell-speak-last-response)))
                         (spoken (cadr (nth 2 events))))
                    (should
                     (equal (mapcar #'car events) '(stop icon speak)))
                    (should
                     (equal (substring-no-properties spoken)
                            "First answer\nSecond answer"))
                    (should
                     (eq
                      (emacsvox-agent-shell-test--face-at-text
                       spoken "First")
                      'agent-shell-markdown-bold)))
                  (should (= (point) point-before))
                  (should
                   (= (with-current-buffer shell (point))
                      shell-point-before)))))))
      (when (buffer-live-p viewport)
        (kill-buffer viewport))
      (when (buffer-live-p shell)
        (kill-buffer shell)))))

(ert-deftest emacsvox-agent-shell-response-commands-report-empty-session ()
  "Explicit response commands should report when no answer is available."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (let ((position (point)))
      (cl-letf (((symbol-function 'shell-maker-history) (lambda () nil)))
        (dolist (command '(emacsvox-agent-shell-speak-last-response
                           emacsvox-agent-shell-speak-response-overview))
          (should
           (equal
            (emacsvox-agent-shell-test--capture-events
              (funcall command))
            '((icon warn-user)
              (speak "No agent response available."))))))
      (should (= (point) position)))))

(ert-deftest emacsvox-agent-shell-user-message-fixture-is-semantic ()
  "A restored user-message fixture should retain its speaker identity."
  (let* ((updates
          (emacsvox-agent-shell-test--session-updates
           "user-message-chunk.traffic" "user_message_chunk"))
         (text (map-nested-elt
                (car updates) '(:object params update content text))))
    (should (= 1 (length updates)))
    (should
     (equal
      (emacsvox-agent-shell-test--speak-pending
       (list (cons "fixture-user_message_chunk" text)))
      (list (list 'icon 'item)
            (list 'speak (concat "User: " text)))))))

(ert-deftest emacsvox-agent-shell-enable-activates-existing-shells-symmetrically ()
  "Enable should fully activate existing shells and disable should restore them."
  (let ((automatic (generate-new-buffer " *agent-shell-automatic-test*"))
        (override (generate-new-buffer " *agent-shell-override-test*"))
        (agent-shell-mode-hook nil)
        (agent-shell-viewport-edit-mode-hook nil)
        (agent-shell-viewport-view-mode-hook nil)
        automatic-pronunciations
        override-pronunciations)
    (unwind-protect
        (progn
          (with-current-buffer automatic
            (setq major-mode 'agent-shell-mode)
            (setq-local
             agent-shell--state
             (list (cons :buffer automatic)
                   (cons :event-subscriptions nil)))
            (setq-local emacsvox-aural-module 'comint)
            (setq-local emacsvox-aural-source-transform-function #'identity)
            (setq-local emacsvox-agent-shell-speech-level 'response)
            (kill-local-variable 'emacsvox-comint-autospeak)
            (kill-local-variable 'tts-punctuation-mode)
            (setq automatic-pronunciations
                  (make-hash-table :test #'equal))
            (puthash "custom" "pronunciation" automatic-pronunciations)
            (setq-local emacsvox-pronounce-table automatic-pronunciations))
          (with-current-buffer override
            (setq major-mode 'agent-shell-mode)
            (setq-local
             agent-shell--state
             (list (cons :buffer override)
                   (cons :event-subscriptions nil)))
            (setq-local emacsvox-agent-shell-speech-level 'response)
            (setq-local emacsvox-comint-autospeak nil))
          (cl-letf (((symbol-function
                      'emacsvox-agent-shell--upgrade-response-monitoring)
                     #'ignore)
                    ((symbol-function 'emacsvox-agent-shell--install-advice)
                     #'ignore)
                    ((symbol-function 'emacsvox-agent-shell--remove-advice)
                     #'ignore)
                    ((symbol-function 'buffer-list)
                     (lambda () (list automatic override))))
            (emacsvox-agent-shell-enable)
            (emacsvox-agent-shell-enable)
            (with-current-buffer automatic
              (should emacsvox-agent-shell--buffer-activation-active-p)
              (should (eq emacsvox-aural-module 'agent-shell))
              (should
               (eq emacsvox-aural-source-transform-function
                   #'emacsvox-agent-shell--prepare-speech-text))
              (should (local-variable-p 'emacsvox-comint-autospeak))
              (should emacsvox-comint-autospeak)
              (should (emacsvox-agent-shell--should-speak-p automatic))
              (should (local-variable-p 'tts-punctuation-mode))
              (should-not (eq emacsvox-pronounce-table
                              automatic-pronunciations))
              (should (= 4 (length (map-elt
                                    agent-shell--state
                                    :event-subscriptions)))))
            (with-current-buffer override
              (should (local-variable-p 'emacsvox-comint-autospeak))
              (should-not emacsvox-comint-autospeak)
              (should-not (emacsvox-agent-shell--should-speak-p override))
              (should (= 4 (length (map-elt
                                    agent-shell--state
                                    :event-subscriptions))))
              ;; Changes made after activation belong to the user.
              (setq-local emacsvox-aural-module 'custom-agent)
              (setq-local emacsvox-aural-source-transform-function #'ignore)
              (puthash "session" "override" emacsvox-pronounce-table)
              (setq override-pronunciations emacsvox-pronounce-table))
            ;; Cleaning one owner must not affect another live session.
            (with-current-buffer automatic
              (emacsvox-agent-shell--buffer-cleanup)
              (should-not emacsvox-agent-shell--buffer-activation-active-p)
              (should-not emacsvox-agent-shell--buffer-activation-values)
              (should (eq emacsvox-aural-module 'comint))
              (should (eq emacsvox-aural-source-transform-function #'identity))
              (should-not (local-variable-p 'emacsvox-comint-autospeak))
              (should-not (local-variable-p 'tts-punctuation-mode))
              (should (eq emacsvox-pronounce-table
                          automatic-pronunciations))
              (should-not (map-elt agent-shell--state
                                   :event-subscriptions)))
            (with-current-buffer override
              (should emacsvox-agent-shell--buffer-activation-active-p)
              (should (= 4 (length (map-elt
                                    agent-shell--state
                                    :event-subscriptions)))))
            (emacsvox-agent-shell-disable)
            (emacsvox-agent-shell-disable)
            (with-current-buffer override
              (should-not emacsvox-agent-shell--buffer-activation-active-p)
              (should (local-variable-p 'emacsvox-comint-autospeak))
              (should-not emacsvox-comint-autospeak)
              (should (eq emacsvox-aural-module 'custom-agent))
              (should (eq emacsvox-aural-source-transform-function #'ignore))
              (should (eq emacsvox-pronounce-table override-pronunciations))
              (should (equal (gethash "session" emacsvox-pronounce-table)
                             "override"))
              (should-not (map-elt agent-shell--state
                                   :event-subscriptions)))))
      (when (buffer-live-p automatic)
        (kill-buffer automatic))
      (when (buffer-live-p override)
        (kill-buffer override)))))

(ert-deftest emacsvox-agent-shell-enable-disable-manages-current-targets ()
  "Enable and disable should manage the hook and existing advice targets."
  (let ((saved-hook agent-shell-mode-hook)
        (saved-viewport-edit-hook agent-shell-viewport-edit-mode-hook)
        (saved-viewport-view-hook agent-shell-viewport-view-mode-hook)
        (saved-advice (emacsvox-agent-shell-test--saved-advice-state)))
    (unwind-protect
        (progn
          (emacsvox-agent-shell-enable)
          (should-not (memq #'emacsvox-agent-shell-speech-setup
                            agent-shell-mode-hook))
          (should (memq #'emacsvox-agent-shell--buffer-setup
                        agent-shell-mode-hook))
          (should
           (memq #'emacsvox-agent-shell--table-navigation-setup
                 agent-shell-viewport-edit-mode-hook))
          (should
           (memq #'emacsvox-agent-shell--table-navigation-setup
                 agent-shell-viewport-view-mode-hook))
          (should-not
           (memq #'emacsvox-agent-shell--permission-event-setup
                 agent-shell-mode-hook))
          (should-not
           (memq #'emacsvox-agent-shell--lifecycle-event-setup
                 agent-shell-mode-hook))
          (should-not
           (memq #'emacsvox-agent-shell--tool-call-event-setup
                 agent-shell-mode-hook))
          (dolist (entry emacsvox-agent-shell--advice-list)
            (pcase-let ((`(,target ,_where ,function) entry))
              (when (fboundp target)
                (should (advice-member-p function target)))))
          (emacsvox-agent-shell-disable)
          (should-not (memq #'emacsvox-agent-shell-speech-setup
                            agent-shell-mode-hook))
          (should-not (memq #'emacsvox-agent-shell--buffer-setup
                            agent-shell-mode-hook))
          (should-not
           (memq #'emacsvox-agent-shell--table-navigation-setup
                 agent-shell-viewport-edit-mode-hook))
          (should-not
           (memq #'emacsvox-agent-shell--table-navigation-setup
                 agent-shell-viewport-view-mode-hook))
          (should-not (memq #'emacsvox-agent-shell--permission-event-setup
                            agent-shell-mode-hook))
          (should-not (memq #'emacsvox-agent-shell--lifecycle-event-setup
                            agent-shell-mode-hook))
          (should-not (memq #'emacsvox-agent-shell--tool-call-event-setup
                            agent-shell-mode-hook))
          (dolist (entry emacsvox-agent-shell--advice-list)
            (pcase-let ((`(,target ,_where ,function) entry))
              (should-not (advice-member-p function target)))))
      (setq agent-shell-mode-hook saved-hook)
      (setq agent-shell-viewport-edit-mode-hook saved-viewport-edit-hook
            agent-shell-viewport-view-mode-hook saved-viewport-view-hook)
      (emacsvox-agent-shell-test--restore-advice-state saved-advice))))

(ert-deftest emacsvox-agent-shell-enable-disable-feedback-is-native ()
  "Interactive integration lifecycle feedback submits atomically."
  (let ((agent-shell-mode-hook nil)
        (agent-shell-viewport-edit-mode-hook nil)
        (agent-shell-viewport-view-mode-hook nil))
    (cl-letf (((symbol-function 'called-interactively-p)
               (lambda (&rest _) t))
              ((symbol-function
                'emacsvox-agent-shell--upgrade-response-monitoring)
               #'ignore)
              ((symbol-function 'emacsvox-agent-shell--install-advice)
               #'ignore)
              ((symbol-function 'emacsvox-agent-shell--remove-advice)
               #'ignore)
              ((symbol-function 'buffer-list) (lambda () nil)))
      (dolist
          (case
           '((emacsvox-agent-shell-enable
              "Enabled Emacsvox agent-shell support")
             (emacsvox-agent-shell-disable
              "Disabled Emacsvox agent-shell support")))
        (let* ((presentations
                (emacsvox-agent-shell-test--capture-presentations
                  (funcall (car case))))
               (presentation (car presentations)))
          (should (= 1 (length presentations)))
          (should (eq (car presentation) 'submit))
          (should (equal (nth 1 presentation) (cadr case)))
          (should
           (eq (plist-get (nth 2 presentation) :role) 'agent-session))
          (should (eq (nth 4 presentation) 'state-change)))))))

(ert-deftest emacsvox-agent-shell-vertical-motion-silences-toggle-hint ()
  "Arrowing should filter the toggle hint until cursor sensors have run."
  (dolist (command '(next-line previous-line))
    (with-temp-buffer
      (setq major-mode 'agent-shell-mode)
      (setq-local ems--message-filter "Decrypting")
      (let ((this-command command))
        (emacsvox-agent-shell--filter-vertical-toggle-hint))
      (should (string-match-p ems--message-filter "Decrypting"))
      (should (string-match-p ems--message-filter "Press RET to toggle"))
      (emacsvox-agent-shell--restore-message-filter)
      (should (equal ems--message-filter "Decrypting")))))

(ert-deftest emacsvox-agent-shell-toggle-hint-filter-is-narrow ()
  "Non-vertical commands should not alter the message filter."
  (dolist (command '(forward-char agent-shell-next-item ignore))
    (with-temp-buffer
      (setq major-mode 'agent-shell-mode)
      (setq-local ems--message-filter "original")
      (let ((this-command command))
        (emacsvox-agent-shell--filter-vertical-toggle-hint))
      (should (equal ems--message-filter "original")))))

(ert-deftest emacsvox-agent-shell-vertical-entry-adds-block-facts-once ()
  "Arrow movement should add facts only when it enters another block."
  (emacsvox-agent-shell-test--with-semantic-blocks
    (let* ((locations (emacsvox-agent-shell--block-locations))
           (response
            (seq-find
             (lambda (location)
               (eq (plist-get location :type) 'agent-response))
             locations))
           (plan
            (seq-find
             (lambda (location)
               (eq (plist-get location :type) 'plan))
             locations))
           entered-facts entered-module entered-occasion same-block-facts)
      (goto-char (plist-get response :position))
      (let ((this-command 'next-line))
        (emacsvox-agent-shell--vertical-navigation-pre-command))
      (goto-char (plist-get plan :position))
      (emacsvox-agent-shell--speak-line-around
       (lambda (&rest _)
         (setq
          entered-facts (copy-tree emacsvox-aural-submission-facts)
          entered-module emacsvox-aural-submission-module
          entered-occasion emacsvox-aural-submission-occasion)))
      (should (eq (plist-get entered-facts :role) 'agent-plan))
      (should (eq (plist-get entered-facts :agent-block-kind) 'plan))
      (should (eq (plist-get entered-facts :visibility) 'expanded))
      (should (equal (plist-get entered-facts :events) '(focus-entered)))
      (should (eq entered-module 'agent-shell))
      (should (eq entered-occasion 'navigation))
      (emacsvox-agent-shell--vertical-navigation-post-command)
      (goto-char (plist-get plan :position))
      (let ((this-command 'next-line))
        (emacsvox-agent-shell--vertical-navigation-pre-command))
      (search-forward "One step")
      (let ((emacsvox-aural-submission-facts nil))
        (emacsvox-agent-shell--speak-line-around
         (lambda (&rest _)
           (setq same-block-facts emacsvox-aural-submission-facts))))
      (should-not same-block-facts))))

(ert-deftest emacsvox-agent-shell-line-navigation-speech-is-bounded ()
  "Line navigation should bound only its speech copy."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (let ((emacsvox-agent-shell-line-speech-max-characters 5)
          (emacsvox-agent-shell--line-navigation-speech-p t))
      (let* ((source (propertize "abcdefghij" 'face 'bold))
             (speech
              (emacsvox-agent-shell--prepare-speech-text source)))
        (should
         (equal
          (substring-no-properties speech)
          "abcde [line truncated; 5 characters omitted]"))
        (should (eq (get-text-property 0 'face speech) 'bold))))
    (let ((emacsvox-agent-shell-line-speech-max-characters 5)
          (emacsvox-agent-shell--line-navigation-speech-p nil))
      (should
       (equal
        (emacsvox-agent-shell--prepare-speech-text "abcdefghij")
        "abcdefghij")))))

(ert-deftest emacsvox-agent-shell-physical-line-bypasses-core-length-prompt ()
  "Bounded Agent Shell navigation should not invoke core long-line policy."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (insert "abcdefghij")
    (goto-char (point-min))
    (let ((emacsvox-agent-shell-line-speech-max-characters 5)
          (ems--speak-max-length 4)
          observed-limit
          spoken)
      (emacsvox-agent-shell--speak-line-around
       (lambda (&rest _)
         (setq
          observed-limit ems--speak-max-length
          spoken
          (emacsvox-agent-shell--prepare-speech-text
           (buffer-substring (point-min) (point-max))))))
      (should (= observed-limit most-positive-fixnum))
      (should
       (equal
        spoken "abcde [line truncated; 5 characters omitted]")))))

(ert-deftest emacsvox-agent-shell-visual-line-speech-is-bounded ()
  "Visual line navigation should apply the same compilation bound."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (let ((emacsvox-agent-shell-line-speech-max-characters 5)
          spoken)
      (emacsvox-agent-shell--speak-visual-line-around
       (lambda (&rest _)
         (setq spoken
               (emacsvox-agent-shell--prepare-speech-text "abcdefghij"))))
      (should
       (equal spoken "abcde [line truncated; 5 characters omitted]")))))

(ert-deftest emacsvox-agent-shell-visual-line-keeps-copied-dividers-in-text-mode ()
  "Copied markup must leave the destination's row reader and length limit intact."
  (with-temp-buffer
    (text-mode)
    (insert "ordinary row\n" (propertize "---" 'agent-shell-markdown-frozen t 'display "divider"))
    (goto-char (point-min))
    (let ((ems--speak-max-length 17)
          (emacsvox-agent-shell-line-speech-max-characters 5)
          rows)
      (cl-letf (((symbol-function 'emacsvox-speak--present-physical-line)
                 (lambda (&rest _) (ert-fail "A copied divider replaced the row reader"))))
        (dotimes (_ 2)
          (emacsvox-agent-shell--speak-visual-line-around
           (lambda () (push (list (line-number-at-pos) ems--speak-max-length) rows)))
          (forward-line 1)))
      (should (equal (nreverse rows) '((1 17) (2 17)))))))

(ert-deftest emacsvox-agent-shell-visual-line-kill-survives-advice-load-order ()
  "Both module load orders preserve the prompt and speak only deleted input."
  (let ((emacs (expand-file-name invocation-name invocation-directory))
        (root emacsvox-agent-shell-test--repository-directory))
    (dolist (order '(("core/emacsvox-advice.el" "integrations/agent-shell/emacsvox-agent-shell.el")
                     ("integrations/agent-shell/emacsvox-agent-shell.el" "core/emacsvox-advice.el")))
      (with-temp-buffer
        (let ((status
               (call-process
                emacs nil t nil "-Q" "--batch" "--eval"
                (prin1-to-string
                 `(progn
                    (require 'package)
                    (setq load-path ',load-path
                          package-user-dir ,package-user-dir
                          package-directory-list ',package-directory-list
                          load-prefer-newer t)
                    (package-initialize)
                    (dolist (file ',order)
                      (load (expand-file-name (concat "lisp/" file) ,root)
                            nil nil t))))
                "-l" (expand-file-name "test/emacsvox-agent-shell-tests.el" root)
                "--eval"
                (concat "(ert-run-tests-batch-and-exit "
                        "'emacsvox-agent-shell-visual-line-kill-speaks-only-killed-input)"))))
          (unless (eq status 0)
            (ert-fail (format "Load order %S: %s" order (buffer-string)))))))))

(ert-deftest emacsvox-agent-shell-visual-line-kill-speaks-only-killed-input ()
  "A visual-line kill should omit the prompt and its visible chat label."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (insert
     (propertize
      "Codex> " 'font-lock-face
      '(comint-highlight-prompt comint-highlight-prompt))
     "this ")
    (goto-char (+ (point-min) (length "Codex> ")))
    (let ((emacsvox-agent-shell--chat-label-context
           '(:category agent-shell-chat-me :text "Me" :editable t))
          spoken)
      (cl-letf (;; Batch frames do not provide reliable visual-line geometry.
                ((symbol-function 'posn-at-point)
                 (lambda (&rest _) '(nil nil nil nil nil nil (0 . 0))))
                ((symbol-function 'end-of-visual-line)
                 (lambda (&optional _)
                   (goto-char (line-end-position))))
                ((symbol-function 'emacsvox-icon)
                 (lambda (&rest _) nil))
                ((symbol-function 'tts-speak)
                 (lambda (text)
                   (push (substring-no-properties text) spoken))))
        (funcall-interactively #'kill-visual-line))
      (should (equal (nreverse spoken) '("this ")))
      (should (equal (buffer-string) "Codex> ")))))

(defun emacsvox-agent-shell-test--folded-heading-buffer (id label expanded function)
  "Call FUNCTION in a rendered heading for ID and LABEL, with EXPANDED state."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "Before\n")
      (let* ((range
              (agent-shell-ui-update-fragment
               (agent-shell-ui-make-fragment-model
                :namespace-id "issue8" :block-id id
                :label-left label :body "HIDDEN BODY")
               :expanded expanded))
             (start (map-nested-elt range '(:label-left :start))))
        (goto-char (point-max))
        (let ((inhibit-read-only t)) (insert "\nAfter\n"))
        (setq major-mode 'agent-shell-mode
              buffer-invisibility-spec t
              truncate-lines nil
              line-move-visual t)
        (use-local-map agent-shell-mode-map)
        (emacsvox-agent-shell--vertical-toggle-hint-setup)
        (unwind-protect
            (if (display-graphic-p)
                (progn (redisplay t) (funcall function start))
              ;; Batch frames do not expose reliable visual line bounds.
              ;; These short headings fit one row; the graphical case below
              ;; exercises real wrapping without replacing display functions.
              (cl-letf (((symbol-function 'beginning-of-visual-line)
                         (lambda (&rest _) (beginning-of-line)))
                        ((symbol-function 'end-of-visual-line)
                         (lambda (&rest _) (end-of-line))))
                (funcall function start)))
          (emacsvox-agent-shell--vertical-toggle-hint-cleanup))))))

(defun emacsvox-agent-shell-test--heading-arrow (key)
  "Run KEY interactively with the command hooks used by heading navigation."
  (let ((this-command (key-binding (kbd key))))
    (run-hooks 'pre-command-hook)
    (unwind-protect (funcall-interactively this-command 1)
      (run-hooks 'post-command-hook))))

(ert-deftest emacsvox-agent-shell-folded-heading-navigation-cues ()
  "Arrow entry cues real collapsed headings in both directions, like read-line."
  (dolist (case '(("agent_capabilities" "Agent capabilities")
                  ("available_models" "Available models")
                  ("1-notices" "Notices")))
    (emacsvox-agent-shell-test--folded-heading-buffer
     (car case) (cadr case) nil
     (lambda (start)
       (dolist (key '("<down>" "<up>"))
         (goto-char start)
         (forward-line (if (equal key "<down>") -1 1))
         (when (equal key "<up>")
           (goto-char (point-max)) (search-backward "After"))
         (let ((events (emacsvox-agent-shell-test--capture-events
                         (emacsvox-agent-shell-test--heading-arrow key)
                         (when (equal key "<up>")
                           (let ((remaining 5))
                             (while (and (> (point) start)
                                         (not (get-text-property
                                               (point) 'agent-shell-ui-state))
                                         (> remaining 0))
                               (cl-decf remaining)
                               (emacsvox-agent-shell-test--heading-arrow key)))))))
           (should (equal (map-elt (get-text-property (point) 'agent-shell-ui-state)
                                   :collapsed) t))
           (ert-info ((format "Entering %s with %s" (cadr case) key))
             (should (= 1 (cl-count '(icon ellipses) events :test #'equal))))
           (should-not (seq-some (lambda (event)
                                  (and (eq (car event) 'speak)
                                       (string-match-p "HIDDEN BODY" (cadr event))))
                                events)))
         (should (member '(icon ellipses)
                         (emacsvox-agent-shell-test--capture-events
                           (emacsvox-speak-line)))))))))

(ert-deftest emacsvox-agent-shell-expanded-heading-has-no-fold-cue ()
  "Expanded headings and ordinary lines do not announce hidden content."
  (emacsvox-agent-shell-test--folded-heading-buffer
   "agent_capabilities" "Agent capabilities" t
   (lambda (start)
     (goto-char start) (forward-line -1)
     (dotimes (_ 2)
       (should-not (member '(icon ellipses)
                           (emacsvox-agent-shell-test--capture-events
                             (emacsvox-agent-shell-test--heading-arrow "<down>"))))))))

(ert-deftest emacsvox-agent-shell-folded-heading-toggle-state ()
  "Navigation follows the current fold state after expanding and collapsing."
  (emacsvox-agent-shell-test--folded-heading-buffer
   "1-notices" "Notices" nil
   (lambda (start)
     (dolist (expected '(0 1))
       (goto-char start)
       (emacsvox-agent-shell-test--capture-events
         (call-interactively #'agent-shell-ui-toggle-fragment))
       (goto-char start) (forward-line -1)
       (let ((events (emacsvox-agent-shell-test--capture-events
                       (emacsvox-agent-shell-test--heading-arrow "<down>"))))
         (should (= expected (cl-count '(icon ellipses) events :test #'equal))))))))

(ert-deftest emacsvox-agent-shell-folded-heading-customized-cues ()
  "Visibility customization replaces only the fold cue and preserves labels."
  (dolist (fragments '(nil (agent-shell-block-visibility-labels)
                      (agent-shell-block-visibility-cues)
                      (agent-shell-block-visibility-cues
                       agent-shell-block-visibility-labels)))
    (let ((emacsvox-aural-active-scheme 'default)
          (emacsvox-aural-enabled-feature-fragments fragments)
          (emacsvox-aural-user-rules nil)
          (emacsvox-aural-session-rules nil)
          (emacsvox-aural-buffer-rules nil))
      (emacsvox-agent-shell-test--folded-heading-buffer
       "agent_capabilities" "Agent capabilities" nil
       (lambda (start)
         (goto-char start) (forward-line -1)
         (let (plans)
           (cl-letf (((symbol-function 'emacsvox-aural-submit)
                      (lambda (text &rest options)
                        (let ((prepared
                               (emacsvox-aural-prepare-text
                                text (plist-get options :facts)
                                (plist-get options :context)
                                (emacsvox-aural--source-compatibility-actions
                                 (plist-get options :compatibility-actions)))))
                          (setq plans
                                (append plans
                                        (emacsvox-aural--submission-plans-in
                                         prepared)))))))
             (emacsvox-agent-shell-test--heading-arrow "<down>"))
           (let* ((before (mapcan (lambda (plan)
                                   (copy-sequence
                                    (emacsvox-aural-concrete-plan-before plan)))
                                 plans))
                  (after (mapcan (lambda (plan)
                                  (copy-sequence
                                   (emacsvox-aural-concrete-plan-after plan)))
                                plans))
                  (cues (mapcar #'emacsvox-aural-concrete-action-cue before))
                  (custom (memq 'agent-shell-block-visibility-cues fragments)))
             (should plans)
             (should (= (cl-count 'ellipses cues) (if custom 0 1)))
             (should (= (cl-count 'close-object cues) (if custom 1 0)))
             (should (= (cl-count 'left cues) 1))
             (should (= (cl-count "collapsed"
                                  (mapcar #'emacsvox-aural-concrete-action-text after)
                                  :test #'equal)
                        (if (memq 'agent-shell-block-visibility-labels fragments)
                            1 0))))))))))

(ert-deftest emacsvox-agent-shell-folded-heading-graphical-wrapping ()
  "A wrapped heading cues entry once and cues re-entry from below."
  (skip-unless (display-graphic-p))
  (emacsvox-agent-shell-test--folded-heading-buffer
   "available_models"
   (concat "Available models " (make-string (* 3 (window-body-width)) ?x) " FINAL")
   nil
   (lambda (start)
     (goto-char start)
     (let ((end (line-end-position)))
       (save-restriction
         (narrow-to-region (line-beginning-position) end)
         (should (> (count-screen-lines (point-min) (point-max)) 2)))
       (goto-char start) (forward-line -1)
       (let ((events (emacsvox-agent-shell-test--capture-events
                       (emacsvox-agent-shell-test--heading-arrow "<down>"))))
         (should (= 1 (cl-count '(icon ellipses) events :test #'equal)))
         (should (= 1 (cl-count 'speak events :key #'car)))
         (should-not (string-match-p "FINAL" (cadr (assq 'speak events)))))
       (let ((rows 0) events)
         (while (and (< (point) end) (< rows 10))
           (redisplay t)
           (setq events
                 (append events
                         (emacsvox-agent-shell-test--capture-events
                           (emacsvox-agent-shell-test--heading-arrow "<down>"))))
           (cl-incf rows))
         (should (> rows 1))
         (should (< rows 10))
         (should-not (member '(icon ellipses) events))
         (should (seq-some (lambda (event)
                            (and (eq (car event) 'speak)
                                 (string-match-p "FINAL" (cadr event)))) events)))
       (let ((events (emacsvox-agent-shell-test--capture-events
                       (emacsvox-agent-shell-test--heading-arrow "<up>"))))
         (should (= 1 (cl-count '(icon ellipses) events :test #'equal)))
         (should (eq (key-binding (kbd "RET")) 'agent-shell-ui-toggle-fragment))
         (should-not (seq-some (lambda (event)
                                (and (eq (car event) 'speak)
                                     (string-match-p "HIDDEN BODY" (cadr event))))
                              events)))))))

(ert-deftest emacsvox-agent-shell-folded-prompt-padding-graphical-navigation ()
  "Up from the prompt keeps a folded command's speech and Return together."
  (skip-unless (display-graphic-p))
  (require 'agent-shell-chat-mode)
  (save-window-excursion
    (dolist (label (list "check files FINAL"
                         (concat "check files " (make-string (* 2 (window-body-width)) ?x)
                                 " FINAL")))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (set-syntax-table (copy-syntax-table (syntax-table)))
        (modify-syntax-entry ?\n ">")
        (setq major-mode 'agent-shell-mode
              buffer-invisibility-spec t
              truncate-lines nil line-move-visual t
              visual-line-mode t word-wrap t line-move-ignore-invisible t)
        (setq-local shell-maker--config
                    (agent-shell--make-shell-maker-config :prompt "Codex> ")
                    agent-shell--state
                    '((:agent-config . ((:mode-line-name . "Codex"))))
                    agent-shell-chat--labeled t)
        (let* ((range
                (agent-shell-ui-update-fragment
                 (agent-shell-ui-make-fragment-model
                  :namespace-id "padding" :block-id "command"
                  :label-left "Command" :label-right label
                  :body "```console\nHIDDEN COMMAND BODY\n```\n\n\n")
                 :expanded nil))
               (heading-start (map-nested-elt range '(:block :start))))
          ;; The renderer already supplies the two separating newlines.
          (goto-char (point-max))
          (let ((prompt (point)) (inhibit-read-only t))
            (put-text-property (point-min) prompt 'field 'output)
            (insert (propertize "Codex> " 'field 'output
                                'font-lock-face '(comint-highlight-prompt comint-highlight-prompt)
                                'rear-nonsticky '(field font-lock-face)))
            (setq-local comint-last-prompt
                        (cons (copy-marker prompt) (copy-marker (point))))
            (let ((agent-shell-prompt-bar-mode nil)) (agent-shell-chat--relabel)))
          (add-hook 'agent-shell-ui-post-expand-fragment-at-point-hook
                    #'agent-shell--render-markdown nil t)
          (use-local-map agent-shell-mode-map)
          (setq-local emacsvox-agent-shell--speech-control-active t
                      emacsvox-agent-shell-input-activation 'explicit)
          (emacsvox-agent-shell--input-setup)
          (unwind-protect
              (progn
                (goto-char (point-max))
                (redisplay t)
                (let ((events (emacsvox-agent-shell-test--capture-events
                               (funcall-interactively #'previous-line 1))))
                  (should (eq (key-binding (kbd "RET"))
                              'agent-shell-ui-toggle-fragment))
                  (should (= 1 (cl-count 'speak events :key #'car)))
                  (should (string-match-p "FINAL" (cadr (assq 'speak events))))
                  (should-not (seq-some
                               (lambda (event)
                                 (and (eq (car event) 'speak)
                                      (string-match-p "HIDDEN COMMAND BODY" (cadr event))))
                               events)))
                ;; Down must leave the heading; Up must recover its last row.
                (emacsvox-agent-shell-test--capture-events
                 (funcall-interactively #'next-line 1))
                (should (eq (key-binding (kbd "RET")) 'emacsvox-agent-shell-edit-input))
                (emacsvox-agent-shell-test--capture-events
                 (funcall-interactively #'previous-line 1))
                (should (eq (key-binding (kbd "RET")) 'agent-shell-ui-toggle-fragment))
                (emacsvox-agent-shell-test--capture-events
                 (execute-kbd-macro (kbd "RET")))
                (should-not emacsvox-agent-shell--input-editing)
                (should-not (map-elt (get-text-property heading-start 'agent-shell-ui-state)
                                     :collapsed))
                ;; Rendered code leaves a blank visual row above the prompt.
                ;; It must use blank-line feedback, never newline-only speech.
                (goto-char (point-max))
                (let* ((presentations
                        (emacsvox-agent-shell-test--capture-presentations
                          (let ((tts-quiet nil)
                                (tts-speaker-process 'speaker))
                            (cl-letf (((symbol-function 'process-live-p)
                                       (lambda (process) (eq process 'speaker))))
                              (funcall-interactively #'previous-line 1)))))
                       (actions (seq-filter (lambda (p) (eq (car p) 'submit-actions))
                                            presentations)))
                  (should (= 1 (length actions)))
                  (should (eq (plist-get (nth 2 (car actions)) :line-condition)
                              'whitespace-only))
                  (should-not (seq-some (lambda (p) (memq (car p) '(submit speak)))
                                        presentations)))
                ;; An expanded body and the real prompt keep their own actions.
                (goto-char (1- (marker-position (car comint-last-prompt))))
                (let ((origin (point)))
                  (emacsvox-agent-shell--normalize-folded-heading-position)
                  (should (= origin (point))))
                (goto-char (point-max))
                (emacsvox-agent-shell-test--capture-events
                 (execute-kbd-macro (kbd "RET")))
                (should emacsvox-agent-shell--input-editing))
            (emacsvox-agent-shell--input-cleanup)))))))

(ert-deftest emacsvox-agent-shell-folded-visual-line-uses-visible-heading ()
  "Folded visual-line speech should not extract its invisible body."
  (with-temp-buffer
    (let ((start (point))
          spoken)
      (insert "Thought heading\n")
      (let ((body-start (point)))
        (insert (make-string 10000 ?x))
        (add-text-properties body-start (point) '(invisible t)))
      (add-text-properties
       start (point)
       '(agent-shell-ui-state ((:qualified-id . "1-agent_thought_chunk")
                               (:collapsed . t))))
      (add-text-properties
       start (+ start (length "Thought heading"))
       '(agent-shell-ui-section label-left))
      (setq major-mode 'agent-shell-mode
            buffer-invisibility-spec t)
      (goto-char start)
      (cl-letf
          (((symbol-function 'emacsvox-speak--present-physical-line)
            (lambda (&rest _)
              (ert-fail "Folded navigation used physical-line speech"))))
        (emacsvox-agent-shell--speak-visual-line-around
         (lambda (&rest _)
           (setq spoken
                 (buffer-substring-no-properties
                  (point-min) (point-max))))))
      (should (equal spoken "Thought heading")))))

(ert-deftest emacsvox-agent-shell-folded-navigation-restores-heading-actions ()
  "Visual motion past hidden text must still land on an actionable heading."
  (with-temp-buffer
    (insert "Previous row\n\n")
    (let* ((range
            (agent-shell-ui-update-fragment
             (agent-shell-ui-make-fragment-model
              :namespace-id "1" :block-id "agent_thought_chunk"
              :label-left "Thinking" :body "Hidden reasoning summary")
             :expanded nil))
           (start (map-nested-elt range '(:block :start)))
           (end (map-nested-elt range '(:block :end)))
           (heading-end (map-nested-elt range '(:label-left :end))))
      (setq major-mode 'agent-shell-mode
            buffer-invisibility-spec t)
      (use-local-map (make-sparse-keymap))
      (local-set-key (kbd "RET") 'agent-shell-submit)
      (dolist (case '((next-line forward 1) (previous-line backward 1)
                      (next-line forward -1) (previous-line backward -1)))
        (pcase-let ((`(,command ,direction ,count) case))
          (goto-char (point-min))
          (let ((ems--interactive-fn-name command)
                (line-move-visual t)
                (visual-line-mode t)
                (emacsvox-agent-shell--vertical-navigation-active-p t)
                (emacsvox-agent-shell--vertical-navigation-origin nil)
                presented facts spoken)
            ;; Reproduce the display engine's landing at the padding newline,
            ;; outside the fragment's state and heading keymap.  Batch frames
            ;; do not reliably reproduce visual motion over invisible text.
            (cl-letf
                (((symbol-function
                   'emacsvox-agent-shell--present-current-navigation-line)
                  (lambda ()
                    (setq presented (point)
                          facts
                          (emacsvox-agent-shell--vertical-block-entry-facts)))))
              (should
               (eq (emacsvox-agent-shell--vertical-motion-around
                    (lambda (&rest _)
                      (goto-char end)
                      (should (eq (key-binding (kbd "RET"))
                                  'agent-shell-submit))
                      'moved)
                    direction (list count))
                   'moved)))
            (should (= presented (1- heading-end)))
            (should (eq (key-binding (kbd "RET"))
                        'agent-shell-ui-toggle-fragment))
            (should (eq (plist-get facts :visibility) 'folded))
            (should (memq 'focus-entered (plist-get facts :events)))
            (let ((emacsvox-agent-shell--vertical-navigation-active-p nil))
              (emacsvox-agent-shell--speak-visual-line-around
               (lambda (&rest _)
                 (setq spoken (buffer-substring-no-properties
                               (point-min) (point-max))))))
            (should (equal spoken
                           (buffer-substring-no-properties
                            start heading-end)))))))))

(ert-deftest emacsvox-agent-shell-folded-navigation-preserves-other-positions ()
  "Blank lines, prompt text, and valid wrapped headings retain their point."
  (dolist (expanded '(nil t))
    (with-temp-buffer
      (let* ((range
              (agent-shell-ui-update-fragment
               (agent-shell-ui-make-fragment-model
                :namespace-id "1" :block-id "tool-1"
                :label-left "completed"
                :label-right (make-string 100 ?x)
                :body "Tool output\n\n")
               :expanded expanded))
             (end (map-nested-elt range '(:block :end)))
             (wrapped (+ 20 (map-nested-elt range '(:label-right :start)))))
        (goto-char (point-max))
        (let ((prompt (point)))
          (let ((inhibit-read-only t)) (insert "Codex> "))
          (setq major-mode 'agent-shell-mode
                buffer-invisibility-spec t)
          (dolist (destination (append (list wrapped (1+ end) prompt)
                                      (and expanded (list end))))
            (goto-char (point-min))
            (let ((ems--interactive-fn-name 'next-line)
                  (line-move-visual t)
                  (visual-line-mode t)
                  presented)
              (cl-letf
                  (((symbol-function
                     'emacsvox-agent-shell--present-current-navigation-line)
                    (lambda () (setq presented (point)))))
                (emacsvox-agent-shell--vertical-motion-around
                 (lambda (&rest _) (goto-char destination)) 'forward '(1)))
              (should (= presented destination)))))))))

(ert-deftest emacsvox-agent-shell-folded-wrapped-heading-speaks-current-row ()
  "Wrapped folded headings should not repeat their complete physical line."
  (with-temp-buffer
    (let* ((row-width 20)
           (command (concat "command " (make-string 80 ?x)))
           (range
            (agent-shell-ui-update-fragment
             (agent-shell-ui-make-fragment-model
              :namespace-id "1" :block-id "tool-1"
              :label-left "completed" :label-right command
              :body "hidden tool output")
             :expanded nil))
           (heading-start (map-nested-elt range '(:block :start)))
           spoken narrowed-end)
      (setq major-mode 'agent-shell-mode
            buffer-invisibility-spec t)
      (goto-char heading-start)
      (let ((heading-end (line-end-position)))
        ;; Model the second display row deterministically.  Batch frames do
        ;; not reliably expose terminal wrapping to `vertical-motion'.
        (goto-char (+ heading-start row-width))
        (should
         (eq (get-text-property (point) 'agent-shell-ui-section)
             'label-right))
        (cl-letf
            (((symbol-function 'beginning-of-visual-line)
              (lambda (&rest _)
                (goto-char
                 (+ heading-start
                    (* row-width
                       (/ (- (point) heading-start) row-width))))))
             ((symbol-function 'end-of-visual-line)
              (lambda (&rest _)
                (goto-char (min heading-end (+ (point) (1- row-width))))))
             ((symbol-function 'vertical-motion)
              (lambda (rows &rest _)
                (should (= rows 1))
                (forward-char row-width)
                1))
             ((symbol-function 'emacsvox-speak--present-physical-line)
              (lambda (&rest _)
                (ert-fail "Wrapped heading used physical-line speech"))))
          (emacsvox-agent-shell--speak-visual-line-around
           (lambda (&rest _)
             (let ((bounds
                    (emacsvox-agent-shell--visual-line-source-bounds)))
               (setq
                narrowed-end (point-max)
                spoken
                (buffer-substring-no-properties
                 (car bounds) (cdr bounds)))))))
        (should (= narrowed-end heading-end))
        (should-not (string-match-p "completed" spoken))
        (should (string-match-p "x" spoken))
        (should (= (length spoken) row-width))))))

(ert-deftest emacsvox-agent-shell-collapsed-body-keeps-visual-line-presenter ()
  "Collapsed fragment metadata on body text must not force physical lines."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (insert
     (propertize
      "wrapped body text"
      'agent-shell-ui-state
      '((:qualified-id . "1-agent_message_chunk") (:collapsed . t))
      'agent-shell-ui-section 'body))
    (goto-char (point-min))
    (let (presenter)
      (cl-letf
          (((symbol-function 'emacsvox-speak--present-physical-line)
            (lambda (&rest _) (setq presenter 'physical))))
        (emacsvox-agent-shell--speak-visual-line-around
         (lambda (&rest _) (setq presenter 'visual))))
      (should (eq presenter 'visual)))))

(ert-deftest emacsvox-agent-shell-visible-block-text-omits-hidden-content ()
  "Semantic visible text should exclude collapsed buffer intervals."
  (with-temp-buffer
    (insert "before ")
    (let ((hidden-start (point)))
      (insert (make-string 10000 ?x))
      (add-text-properties hidden-start (point) '(invisible t)))
    (insert " after")
    (setq buffer-invisibility-spec t)
    (should
     (equal
      (emacsvox-agent-shell--visible-block-text (point-min) (point-max))
      "before  after"))))

(ert-deftest emacsvox-agent-shell-visual-lines-leave-blank-policy-to-core ()
  "Agent Shell should not duplicate core visual-line blank presentation."
  (dolist (case '((agent-shell-mode "")
                  (agent-shell-mode "  ")
                  (agent-shell-viewport-view-mode "")
                  (agent-shell-viewport-edit-mode "\t")
                  (agent-shell-mode "content")))
    (let ((buffer (generate-new-buffer " *agent-shell-visual-line-test*"))
          events)
      (unwind-protect
          (save-window-excursion
            (switch-to-buffer buffer)
            (insert (nth 1 case))
            (goto-char (point-min))
            (setq major-mode (nth 0 case))
            (cl-letf
                (((symbol-function 'tts-stop)
                  (lambda (&rest _)
                    (ert-fail "Agent Shell stopped core visual speech")))
                 ((symbol-function 'emacsvox-speak--present-line-condition)
                  (lambda (&rest _)
                    (ert-fail "Agent Shell duplicated core blank feedback"))))
              (emacsvox-agent-shell--speak-visual-line-around
               (lambda (&rest _) (push 'original events))))
            (should (equal events '(original))))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))

(ert-deftest emacsvox-agent-shell-visual-line-keeps-nonblank-eol-speech ()
  "A prompt field boundary must not replace Agent Shell speech with a tone."
  (let ((buffer
         (generate-new-buffer " *agent-shell-visual-eol-test*"))
        events)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (insert
           (propertize
            "Codex> " 'field 'output 'rear-nonsticky '(field))
           "\n\n")
          (goto-char (point-min))
          (goto-char (line-end-position))
          (setq major-mode 'agent-shell-mode)
          (visual-line-mode 1)
          (cl-letf
              (((symbol-function 'beginning-of-visual-line)
                (lambda (&rest _) (goto-char (line-beginning-position))))
               ((symbol-function 'end-of-visual-line)
                (lambda (&rest _) (goto-char (line-end-position))))
               ((symbol-function 'emacsvox-aural-submit)
                (lambda (content &rest _)
                  (push (list 'speak content) events)))
               ((symbol-function 'emacsvox-aural-submit-actions)
                (lambda (&rest arguments)
                  (push (list 'actions arguments) events))))
            (emacsvox-speak-visual-line))
          (should (equal (nreverse events) '((speak "Codex> ")))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest emacsvox-agent-shell-folded-header-is-not-a-blank-line ()
  "Invisible folded content must not turn its visible header into a blank."
  (emacsvox-agent-shell-test--with-semantic-blocks
    (visual-line-mode 1)
    (let ((location
           (seq-find
            (lambda (item)
              (and
               (eq (plist-get item :visibility) 'folded)
               (get-char-property
                (plist-get item :position) 'invisible)))
            (emacsvox-agent-shell--block-locations))))
      (should location)
      (goto-char (plist-get location :position))
      (should-not (emacsvox-speak--visual-line-condition)))))

(ert-deftest emacsvox-agent-shell-toggle-filter-restores-after-sensors ()
  "Restore the original filter after agent-shell's cursor sensors run."
  (with-temp-buffer
    (cursor-sensor-mode 1)
    (emacsvox-agent-shell--vertical-toggle-hint-setup)
    (should
     (< (seq-position post-command-hook #'cursor-sensor--detect)
        (seq-position
         post-command-hook
         #'emacsvox-agent-shell--restore-message-filter)))
    (kill-local-variable 'ems--message-filter)
    (let ((this-command 'previous-line))
      (emacsvox-agent-shell--filter-vertical-toggle-hint))
    (should (local-variable-p 'ems--message-filter))
    (emacsvox-agent-shell--restore-message-filter)
    (should-not (local-variable-p 'ems--message-filter))
    (emacsvox-agent-shell--vertical-toggle-hint-cleanup)
    (should-not
     (memq #'emacsvox-agent-shell--filter-vertical-toggle-hint
           pre-command-hook))
    (should-not
     (memq #'emacsvox-agent-shell--vertical-navigation-pre-command
           pre-command-hook))
    (should-not
     (memq #'emacsvox-agent-shell--restore-message-filter
           post-command-hook))
    (should-not
     (memq #'emacsvox-agent-shell--vertical-navigation-post-command
           post-command-hook))))

(ert-deftest emacsvox-agent-shell-permission-fixture-is-urgent ()
  "A fixture permission should use native urgency and be spoken in full."
  (let* ((requests
          (emacsvox-agent-shell-test--permission-requests
           "gemini-permission.traffic"))
         (events (mapcar #'emacsvox-agent-shell-test--permission-event
                         requests)))
    (should (= 1 (length events)))
    (should
     (equal
      (emacsvox-agent-shell-test--capture-events
        (dolist (event events)
          (emacsvox-agent-shell--handle-permission-request event)))
      (emacsvox-agent-shell-test--expected-permission-events events)))))

(ert-deftest emacsvox-agent-shell-permission-urgency-reaches-every-stream ()
  "Focused and background permission requests should both remain urgent."
  (let* ((request
          (car (emacsvox-agent-shell-test--permission-requests
                "gemini-permission.traffic")))
         (event (emacsvox-agent-shell-test--permission-event request)))
    (dolist
        (scenario
         '((t notification-stream nil)
           (nil notification-stream t)
           (nil primary-stream nil)))
      (pcase-let ((`(,focused ,notification-stream ,expected-stop) scenario))
        (let ((tts-speaker-process 'primary-stream)
              delivery-policies primary-stop)
          (cl-letf
              (((symbol-function 'emacsvox-agent-shell--session-focused-p)
                (lambda (&optional _) focused))
               ((symbol-function 'tts-notify-process)
                (lambda () notification-stream))
               ((symbol-function 'emacsvox-aural-submit)
                (lambda (&rest _)
                  (push emacsvox-aural-submission-delivery-policy
                        delivery-policies)))
               ((symbol-function 'tts-notify-icon) #'ignore)
               ((symbol-function 'tts-notify)
                (lambda (&rest _)
                  (push emacsvox-aural-submission-delivery-policy
                        delivery-policies)))
               ((symbol-function 'tts-stop)
                (lambda () (setq primary-stop t))))
            (emacsvox-agent-shell--handle-permission-request event))
          (should (equal delivery-policies '(urgent)))
          (should (eq primary-stop expected-stop)))))))

(ert-deftest emacsvox-agent-shell-multiple-permission-fixture-is-complete ()
  "Each permission in a fixture should get a complete announcement."
  (let* ((requests
          (emacsvox-agent-shell-test--permission-requests
           "gemini-multiple-permissions.traffic"))
         (events (mapcar #'emacsvox-agent-shell-test--permission-event
                         requests)))
    (should (= 2 (length events)))
    (should
     (equal
      (emacsvox-agent-shell-test--capture-events
        (dolist (event events)
          (emacsvox-agent-shell--handle-permission-request event)))
      (emacsvox-agent-shell-test--expected-permission-events events)))))

(ert-deftest emacsvox-agent-shell-permission-subscription-is-idempotent ()
  "The public permission subscription should install once and clean up."
  (let ((buffer (generate-new-buffer " *agent-shell-permission-test*")))
    (unwind-protect
        (with-current-buffer buffer
          (setq major-mode 'agent-shell-mode)
          (setq-local agent-shell--state
                      (list (cons :buffer buffer)
                            (cons :event-subscriptions nil)))
          (let* ((request
                  (car (emacsvox-agent-shell-test--permission-requests
                        "gemini-permission.traffic")))
                 (event
                  (emacsvox-agent-shell-test--permission-event request))
                 (data (map-elt event :data)))
            (emacsvox-agent-shell--permission-event-setup)
            (let ((token emacsvox-agent-shell--permission-subscription))
              (emacsvox-agent-shell--permission-event-setup)
              (should (equal token
                             emacsvox-agent-shell--permission-subscription))
              (should (= 2 (length (map-elt
                                    agent-shell--state
                                    :event-subscriptions)))))
            (setq-local emacsvox-agent-shell--pending-speech-qualified-ids
                        '("1-agent_message_chunk"))
            (setq-local emacsvox-agent-shell--pending-bodies
                        (make-hash-table :test #'equal))
            (puthash "1-agent_message_chunk" "Pending answer"
                     emacsvox-agent-shell--pending-bodies)
            (should
             (equal
              (emacsvox-agent-shell-test--capture-events
                (cl-letf (((symbol-function
                            'agent-shell--sync-system-sleep)
                           #'ignore))
                  (agent-shell--emit-event
                   :event 'permission-request :data data)))
              (emacsvox-agent-shell-test--expected-permission-events
               (list event))))
            (should
             (equal emacsvox-agent-shell--pending-speech-qualified-ids
                    '("1-agent_message_chunk")))
            (should (= 1 (hash-table-count
                          emacsvox-agent-shell--pending-bodies)))
            (should (= 1 (hash-table-count
                          emacsvox-agent-shell--permission-action-cache)))
            (emacsvox-agent-shell--permission-event-cleanup)
            (should-not emacsvox-agent-shell--permission-subscription)
            (should-not
             emacsvox-agent-shell--permission-response-subscription)
            (should-not emacsvox-agent-shell--permission-action-cache)
            (should-not (map-elt agent-shell--state
                                 :event-subscriptions))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest emacsvox-agent-shell-permission-announcement-can-be-disabled ()
  "Disabling permission speech should leave a pending response untouched."
  (let ((emacsvox-agent-shell-speak-permissions nil))
    (with-temp-buffer
      (setq-local emacsvox-agent-shell--pending-bodies
                  (make-hash-table :test #'equal))
      (puthash "1-agent_message_chunk" "Pending answer"
               emacsvox-agent-shell--pending-bodies)
      (setq-local emacsvox-agent-shell--pending-speech-qualified-ids
                  '("1-agent_message_chunk"))
      (should-not
       (emacsvox-agent-shell-test--capture-events
         (emacsvox-agent-shell--handle-permission-request
          '((:event . permission-request)
            (:data (:tool-call-id . "tool-id")
                   (:tool-call (:title . "Run command")
                               (:permission-actions
                                ((:option . "Allow")))))))))
      (should
       (equal emacsvox-agent-shell--pending-speech-qualified-ids
              '("1-agent_message_chunk")))
      (should (= 1 (hash-table-count
                    emacsvox-agent-shell--pending-bodies))))))

(ert-deftest emacsvox-agent-shell-permission-responses-are-semantic ()
  "Allow, reject, and cancel responses should identify their outcomes."
  (with-temp-buffer
    (let* ((requests
            (emacsvox-agent-shell-test--permission-requests
             "gemini-multiple-permissions.traffic"))
           (events (mapcar #'emacsvox-agent-shell-test--permission-event
                           requests))
           (first (nth 0 events))
           (second (nth 1 events)))
      (ignore
       (emacsvox-agent-shell-test--capture-events
         (dolist (event events)
           (emacsvox-agent-shell--handle-permission-request event))))
      (should (= 2 (hash-table-count
                    emacsvox-agent-shell--permission-action-cache)))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (emacsvox-agent-shell--handle-permission-response
           (emacsvox-agent-shell-test--permission-response-event
            first "allow_always")))
        '((icon select-object)
          (speak "Permission granted: Always Allow git, head."))))
      (should (= 1 (hash-table-count
                    emacsvox-agent-shell--permission-action-cache)))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (emacsvox-agent-shell--handle-permission-response
           (emacsvox-agent-shell-test--permission-response-event
            second "reject_once")))
        '((icon close-object)
          (speak "Permission denied: Reject."))))
      (should (= 0 (hash-table-count
                    emacsvox-agent-shell--permission-action-cache)))
      (ignore
       (emacsvox-agent-shell-test--capture-events
         (emacsvox-agent-shell--handle-permission-request first)))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (emacsvox-agent-shell--handle-permission-response
           (emacsvox-agent-shell-test--permission-response-event
            first nil t)))
        '((icon close-object)
          (speak "Permission cancelled.")))))))

(ert-deftest emacsvox-agent-shell-lifecycle-transitions-are-semantic ()
  "Public lifecycle events should distinguish processing transitions."
  (let ((emacsvox-agent-shell-signal-processing t)
        (emacsvox-agent-shell-processing-start-icon 'progress)
        (emacsvox-agent-shell-processing-end-icon 'task-done))
    (should
     (equal
      (emacsvox-agent-shell-test--capture-events
        (dolist (event '(((:event . init-started))
                         ((:event . init-finished))
                         ((:event . input-submitted))
                         ((:event . turn-complete)
                          (:data (:stop-reason . "end_turn")))))
          (emacsvox-agent-shell--handle-lifecycle-event event)))
      '((icon progress)
        (icon task-done)
        (icon progress)
        (icon task-done))))))

(ert-deftest emacsvox-agent-shell-setting-warnings-are-semantic-and-deduplicated ()
  "Default-setting warnings should be announced without failing the session."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (setq-local
     agent-shell-section-functions
     '(emacsvox-agent-shell--record-response-section)
     emacsvox-agent-shell--latest-turn-outcome 'completed)
    (let* ((emacsvox-agent-shell-signal-processing t)
           (body
            (concat
             "╭────────────────────────────────────────╮\n"
             "│ Warning: Could not set model to bad: refused │\n"
             "╰────────────────────────────────────────╯"))
           (presentations
            (emacsvox-agent-shell-test--capture-presentations
              (emacsvox-agent-shell-test--render-response-section
               :namespace-id "bootstrapping"
               :block-id "set-model-unapplied"
               :body body))))
      (should (= (length presentations) 1))
      (let ((presentation (car presentations)))
        (should (eq (nth 0 presentation) 'submit))
        (should
         (equal
          (nth 1 presentation)
          "Warning: Could not set model to bad: refused"))
        (should (eq (plist-get (nth 2 presentation) :role) 'agent-error))
        (should
         (equal (plist-get (nth 2 presentation) :events)
                '(operation-failed)))
        (should (eq (nth 3 presentation) 'agent-shell))
        (should (eq (nth 4 presentation) 'notification)))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (emacsvox-agent-shell-test--render-response-section
           :namespace-id "bootstrapping"
           :block-id "set-model-unapplied"
           :body body))
        nil))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (emacsvox-agent-shell-test--render-response-section
           :namespace-id "turn-1"
           :block-id "set-model-unapplied"
           :body body :create-new t))
        nil))
      (should (eq emacsvox-agent-shell--latest-turn-outcome 'completed))
      (should (= (hash-table-count
                  emacsvox-agent-shell--setting-warning-cache)
                 1)))))

(ert-deftest emacsvox-agent-shell-focused-announcement-is-one-submission ()
  "Focused icon and speech feedback use one native aural transaction."
  (let (captured direct-output)
    (cl-letf
        (((symbol-function 'emacsvox-agent-shell--session-focused-p)
          (lambda (&optional _) t))
         ((symbol-function 'emacsvox-aural-submit)
          (lambda (content &rest arguments)
            (push
             (list
              content
              arguments
              (copy-tree (plist-get arguments :facts))
              (plist-get arguments :module)
              (plist-get arguments :occasion))
             captured)))
         ((symbol-function 'emacsvox-icon)
          (lambda (&rest _) (push 'icon direct-output)))
         ((symbol-function 'tts-speak)
          (lambda (&rest _) (push 'speech direct-output))))
      (emacsvox-agent-shell--deliver-announcement
       (emacsvox-agent-shell--presentation-facts
        'agent-error 'processing-failed)
       'notification 'warn-user
       "Agent error: Connection lost."))
    (should-not direct-output)
    (should (= (length captured) 1))
    (pcase-let* ((`(,content ,arguments ,facts ,module ,occasion)
                   (car captured))
                 (actions
                  (plist-get arguments :compatibility-actions)))
      (should (equal content "Agent error: Connection lost."))
      (should (eq (plist-get facts :role) 'agent-error))
      (should (equal (plist-get facts :events) '(processing-failed)))
      (should (eq module 'agent-shell))
      (should (eq occasion 'notification))
      (should
       (equal
        (mapcar #'emacsvox-aural-compatibility-action-value actions)
        '(warn-user))))))

(ert-deftest emacsvox-agent-shell-lifecycle-carries-aural-facts ()
  "Configured processing icons retain semantic lifecycle facts and context."
  (let ((emacsvox-agent-shell-signal-processing t)
        (emacsvox-agent-shell-processing-start-icon 'progress)
        (emacsvox-agent-shell-processing-end-icon 'task-done)
        captured
        direct-output)
    (cl-letf
        (((symbol-function 'emacsvox-agent-shell--begin-response-turn)
          #'ignore)
         ((symbol-function 'emacsvox-agent-shell--finish-response-turn)
          #'ignore)
         ((symbol-function 'emacsvox-agent-shell--speech-level-at-least-p)
          (lambda (&rest _) t))
         ((symbol-function 'emacsvox-agent-shell--session-focused-p)
          (lambda (&rest _) t))
         ((symbol-function 'emacsvox-aural-submit-actions)
          (lambda (&rest arguments)
            (let* ((actions
                    (plist-get arguments :compatibility-actions))
                   (icon
                    (emacsvox-aural-compatibility-action-value
                     (car actions))))
              (push
               (list
                icon
                (copy-tree (plist-get arguments :facts))
                (plist-get arguments :module)
                (plist-get arguments :occasion))
               captured))))
         ((symbol-function 'emacsvox-icon)
          (lambda (&rest _) (push 'icon direct-output))))
      (emacsvox-agent-shell--handle-lifecycle-event
       '((:event . input-submitted)))
      (emacsvox-agent-shell--handle-lifecycle-event
       '((:event . turn-complete)
         (:data (:stop-reason . "end_turn")))))
    (should-not direct-output)
    (setq captured (nreverse captured))
    (should (equal (mapcar #'car captured) '(progress task-done)))
    (should
     (equal
      (plist-get (cadr (car captured)) :events)
      '(processing-started)))
    (should
     (equal
      (plist-get (cadr (car captured)) :states)
      '(processing)))
    (should
     (equal
      (plist-get (cadr (cadr captured)) :events)
      '(processing-completed)))
    (dolist (entry captured)
      (should (eq (plist-get (cadr entry) :role) 'agent-session))
      (should (eq (caddr entry) 'agent-shell))
      (should (eq (cadddr entry) 'notification)))))

(ert-deftest emacsvox-agent-shell-viewport-subscription-before-activation ()
  "Subscribe from either viewport before loading transcript or event support."
  (with-temp-buffer
    (unless
        (zerop
         (call-process
          (expand-file-name invocation-name invocation-directory) nil t nil
          "-Q" "--batch" "--eval"
          (prin1-to-string
           `(progn
              (setq load-path ',load-path load-prefer-newer t)
              (require 'agent-shell)
              (require 'emacsvox-preamble)
              (load ,(symbol-file 'emacsvox-agent-shell-subscribe-frame 'defun) nil t t)
              (let ((shell (generate-new-buffer "Agent @ subscription"))
                    (view (generate-new-buffer "Agent @ subscription [viewport]")))
                (with-current-buffer shell (setq major-mode 'agent-shell-mode))
                (switch-to-buffer view)
                (dolist (mode '(agent-shell-viewport-view-mode agent-shell-viewport-edit-mode))
                  (setq major-mode mode)
                  (emacsvox-agent-shell-subscribe-frame)
                  (unless (and (emacsvox-agent-shell--session-focused-p shell)
                               (assq (selected-frame) (emacsvox-agent-shell--subscribers shell)))
                    (error "Subscription missed the session in %s" mode))
                  (emacsvox-agent-shell-unsubscribe-frame)
                  (when (emacsvox-agent-shell--subscribers shell)
                    (error "Subscription survived removal in %s" mode))))
              (dolist (feature '(emacsvox-agent-shell emacsvox-agent-shell-events
                                 emacsvox-agent-shell-navigation emacsvox-agent-shell-tables
                                 emacsvox-agent-shell-interaction))
                (when (featurep feature) (error "Subscription loaded %s" feature)))))))
      (ert-fail (buffer-string)))))

(ert-deftest emacsvox-agent-shell-focus-includes-associated-viewport ()
  "A selected shell or its viewport should be the focused session."
  (let ((shell (generate-new-buffer "Codex Agent @ focus-test"))
        (viewport (generate-new-buffer
                   "Codex Agent @ focus-test [viewport]"))
        (other (generate-new-buffer " *agent-shell-other*"))
        (emacsvox-agent-shell-foreground-speech-level 'response)
        (emacsvox-agent-shell-background-speech-level 'notify))
    (unwind-protect
        (save-window-excursion
          (with-current-buffer shell
            (setq major-mode 'agent-shell-mode))
          (with-current-buffer viewport
            (setq major-mode 'agent-shell-viewport-view-mode))
          (switch-to-buffer shell)
          (should (emacsvox-agent-shell--session-focused-p shell))
          (should (eq (emacsvox-agent-shell--effective-speech-level shell)
                      'response))
          (switch-to-buffer other)
          (should-not (emacsvox-agent-shell--session-focused-p shell))
          (should (eq (emacsvox-agent-shell--effective-speech-level shell)
                      'notify))
          (switch-to-buffer viewport)
          (should (emacsvox-agent-shell--session-focused-p shell))
          (should (eq (emacsvox-agent-shell--effective-speech-level shell)
                      'response)))
      (dolist (buffer (list shell viewport other))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))

(ert-deftest emacsvox-agent-shell-public-viewport-resolver-owns-workflows ()
  "Public viewport ownership should drive focus and session commands."
  (let ((shell (generate-new-buffer "Codex Agent @ public-resolver"))
        (viewport
         (generate-new-buffer "Codex Agent @ public-resolver [viewport]"))
        public-calls)
    (unwind-protect
        (save-window-excursion
          (with-current-buffer shell
            (setq major-mode 'agent-shell-mode)
            (setq-local
             agent-shell--state
             '((:agent-config . ((:buffer-name . "Public Resolver")))))
            (setq-local emacsvox-agent-shell-speech-level 'auto)
            (setq-local emacsvox-agent-shell--last-completed-answer
                        "Resolved response")
            (setq-local emacsvox-agent-shell--latest-turn-outcome 'completed))
          (with-current-buffer viewport
            (setq major-mode 'agent-shell-viewport-view-mode))
          (switch-to-buffer viewport)
          (let ((agent-shell-show-context-usage-indicator nil)
                (agent-shell-show-session-id nil))
            (cl-letf
                (((symbol-function 'agent-shell-shell-buffer)
                  (lambda (&rest arguments)
                    (push (cons (current-buffer) arguments) public-calls)
                    (should
                     (eq (plist-get arguments :viewport-buffer) viewport))
                    (should (eq (plist-get arguments :no-error) t))
                    (should (eq (plist-get arguments :no-create) t))
                    shell))
                 ((symbol-function 'agent-shell-viewport--shell-buffer) nil)
                 ((symbol-function 'agent-shell-status)
                  (lambda (&rest arguments)
                    (should (eq (plist-get arguments :shell-buffer) shell))
                    'ready))
                 ((symbol-function 'shell-maker-busy) (lambda () nil))
                 ((symbol-function 'agent-shell--project-name)
                  (lambda ()
                    (should (eq (current-buffer) shell))
                    "correct-project"))
                 ((symbol-function 'agent-shell-get-model-name)
                  (lambda (_state) nil))
                 ((symbol-function 'agent-shell-get-thought-level-name)
                  (lambda (_state) nil))
                 ((symbol-function 'agent-shell-get-mode-name)
                  (lambda (_state) nil)))
              (should-not
               (fboundp 'agent-shell-viewport--shell-buffer))
              (should (emacsvox-agent-shell--session-focused-p shell))
              (with-current-buffer viewport
                (should
                 (equal
                  (emacsvox-agent-shell-test--capture-events
                    (emacsvox-agent-shell-speak-last-response))
                  '((stop nil)
                    (icon item)
                    (speak "Resolved response")))))
              (with-current-buffer viewport
                (cl-letf (((symbol-function 'completing-read)
                           (lambda (&rest _) "notify")))
                  (should
                   (equal
                    (emacsvox-agent-shell-test--capture-events
                      (emacsvox-agent-shell-select-speech-level))
                    '((icon select-object)
                      (speak
                       "Agent speech notify for Codex Agent @ public-resolver."))))))
              (with-current-buffer shell
                (should (eq emacsvox-agent-shell-speech-level 'notify)))
              (let ((state (emacsvox-agent-shell--header-state viewport)))
                (should (equal (plist-get state :agent)
                               "Public Resolver agent"))
                (should (equal (plist-get state :project)
                               "correct-project"))))
            (should public-calls)
            (dolist (call public-calls)
              (should (eq (car call) viewport))
              (should
               (equal
                (cdr call)
                (list :viewport-buffer viewport
                      :no-error t
                      :no-create t))))))
      (dolist (buffer (list shell viewport))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))

(ert-deftest emacsvox-agent-shell-stale-viewport-does-not-select-a-session ()
  "A stale viewport should report no session and never use another shell."
  (let ((unrelated (generate-new-buffer "Codex Agent @ unrelated"))
        (viewport (generate-new-buffer "Codex Agent @ stale [viewport]"))
        public-calls)
    (unwind-protect
        (save-window-excursion
          (with-current-buffer unrelated
            (setq major-mode 'agent-shell-mode)
            (setq-local emacsvox-agent-shell-speech-level 'full))
          (with-current-buffer viewport
            (setq major-mode 'agent-shell-viewport-view-mode))
          (switch-to-buffer viewport)
          (cl-letf
              (((symbol-function 'agent-shell-shell-buffer)
                (lambda (&rest arguments)
                  (push arguments public-calls)
                  nil))
               ((symbol-function 'agent-shell-viewport--shell-buffer)
                (lambda (&rest _)
                  (ert-fail "The private resolver must not follow public nil"))))
            (should-not
             (emacsvox-agent-shell--session-focused-p unrelated))
            (with-current-buffer viewport
              (should-not (emacsvox-agent-shell--header-state))
              (dolist
                  (command
                   '(emacsvox-agent-shell-speak-last-response
                     emacsvox-agent-shell-select-speech-level))
                (let ((failure
                       (should-error (funcall command) :type 'user-error)))
                  (should
                   (equal (cadr failure)
                          "This viewport has no agent-shell session")))))
            (with-current-buffer unrelated
              (should (eq emacsvox-agent-shell-speech-level 'full)))
            (should public-calls)
            (dolist (arguments public-calls)
              (should
               (equal
                arguments
                (list :viewport-buffer viewport
                      :no-error t
                      :no-create t))))))
      (dolist (buffer (list unrelated viewport))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))

(ert-deftest emacsvox-agent-shell-speech-level-cycle-is-session-local ()
  "Cycling should reduce speech, cancel queued content, and reset to auto."
  (let ((buffer (generate-new-buffer "Codex Agent @ cycle-test"))
        timer)
    (unwind-protect
        (with-current-buffer buffer
          (setq major-mode 'agent-shell-mode)
          (setq-local emacsvox-agent-shell-speech-level 'auto)
          (setq-local emacsvox-agent-shell--pending-bodies
                      (make-hash-table :test #'equal))
          (puthash "1-agent_message_chunk" "Pending response"
                   emacsvox-agent-shell--pending-bodies)
          (setq timer (run-with-timer 3600 nil #'ignore))
          (setq-local emacsvox-agent-shell--pending-speech-timer timer
                      emacsvox-agent-shell--pending-speech-qualified-ids
                      '("1-agent_message_chunk"))
          (should
           (equal
            (emacsvox-agent-shell-test--capture-events
              (let ((emacsvox-agent-shell-foreground-speech-level 'response)
                    (emacsvox-agent-shell-background-speech-level 'notify))
                (call-interactively
                 #'emacsvox-agent-shell-cycle-speech-level)))
            '((icon select-object)
              (speak
               "Agent speech notify for Codex Agent @ cycle-test."))))
          (should (eq emacsvox-agent-shell-speech-level 'notify))
          (should-not emacsvox-agent-shell--pending-speech-timer)
          (should-not emacsvox-agent-shell--pending-speech-qualified-ids)
          (should (= 0 (hash-table-count
                        emacsvox-agent-shell--pending-bodies)))
          (should
           (equal
            (emacsvox-agent-shell-test--capture-events
              (call-interactively
               #'emacsvox-agent-shell-cycle-speech-level))
            '((icon off)
              (speak "Agent speech quiet for Codex Agent @ cycle-test."))))
          (should (eq emacsvox-agent-shell-speech-level 'quiet))
          (should
           (equal
            (emacsvox-agent-shell-test--capture-events
              (call-interactively
               #'emacsvox-agent-shell-cycle-speech-level))
            '((icon select-object)
              (speak "Agent speech full for Codex Agent @ cycle-test."))))
          (should (eq emacsvox-agent-shell-speech-level 'full))
          (should
           (equal
            (emacsvox-agent-shell-test--capture-events
              (let ((emacsvox-agent-shell-foreground-speech-level 'response)
                    (emacsvox-agent-shell-background-speech-level 'notify))
                (emacsvox-agent-shell-cycle-speech-level t)))
            '((icon select-object)
              (speak "Agent speech automatic: response when focused, notify in background."))))
          (should (eq emacsvox-agent-shell-speech-level 'auto)))
      (when (timerp timer)
        (cancel-timer timer))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest emacsvox-agent-shell-speech-bindings-upgrade-live-map ()
  "Reloading support should install current speech and navigation controls."
  (let* ((map emacsvox-agent-shell--speech-control-map)
         (current-key (kbd "C-c C-q"))
         (background-key (kbd "C-c C-S-q"))
         (speak-source-key (kbd "C-c C-b"))
         (copy-source-key (kbd "C-c C-y"))
         (last-response-key (kbd "C-c r"))
         (response-overview-key (kbd "C-c R"))
         (next-block-key (kbd "C-c ]"))
         (previous-block-key (kbd "C-c ["))
         (context-next-key (kbd "]"))
         (context-previous-key (kbd "["))
         (saved-current (lookup-key map current-key))
         (saved-background (lookup-key map background-key))
         (saved-speak-source (lookup-key map speak-source-key))
         (saved-copy-source (lookup-key map copy-source-key))
         (saved-last-response (lookup-key map last-response-key))
         (saved-response-overview (lookup-key map response-overview-key))
         (saved-next-block (lookup-key map next-block-key))
         (saved-previous-block (lookup-key map previous-block-key))
         (saved-context-next (lookup-key map context-next-key))
         (saved-context-previous (lookup-key map context-previous-key)))
    (unwind-protect
        (progn
          (define-key map current-key
                      #'emacsvox-agent-shell-cycle-speech-level)
          (define-key map background-key nil)
          (define-key map speak-source-key nil)
          (define-key map copy-source-key nil)
          (define-key map last-response-key nil)
          (define-key map response-overview-key nil)
          (define-key map next-block-key nil)
          (define-key map previous-block-key nil)
          (define-key map context-next-key nil)
          (define-key map context-previous-key nil)
          (emacsvox-agent-shell--install-speech-control-bindings)
          (should
           (eq (lookup-key map current-key)
               #'emacsvox-agent-shell-select-speech-level))
          (should
           (eq (lookup-key map background-key)
               #'emacsvox-agent-shell-select-background-speech-level))
          (should
           (eq (lookup-key map speak-source-key)
               #'emacsvox-agent-shell-speak-source-block))
          (should
           (eq (lookup-key map copy-source-key)
               #'emacsvox-agent-shell-copy-source-block))
          (should
           (eq (lookup-key map last-response-key)
               #'emacsvox-agent-shell-speak-last-response))
          (should
           (eq (lookup-key map response-overview-key)
               #'emacsvox-agent-shell-speak-response-overview))
          (should
           (eq (lookup-key map next-block-key)
               #'emacsvox-agent-shell-next-block-of-type))
          (should
           (eq (lookup-key map previous-block-key)
               #'emacsvox-agent-shell-previous-block-of-type))
          (should
           (eq (lookup-key map context-next-key)
               #'emacsvox-agent-shell-next-block-at-point))
          (should
           (eq (lookup-key map context-previous-key)
               #'emacsvox-agent-shell-previous-block-at-point)))
      (define-key map current-key saved-current)
      (define-key map background-key saved-background)
      (define-key map speak-source-key saved-speak-source)
      (define-key map copy-source-key saved-copy-source)
      (define-key map last-response-key saved-last-response)
      (define-key map response-overview-key saved-response-overview)
      (define-key map next-block-key saved-next-block)
      (define-key map previous-block-key saved-previous-block)
      (define-key map context-next-key saved-context-next)
      (define-key map context-previous-key saved-context-previous))))

(ert-deftest emacsvox-agent-shell-speech-level-control-works-in-viewport ()
  "Viewport selectors should target the shell and remain active in tables."
  (let ((shell (generate-new-buffer "Codex Agent @ viewport-level"))
        (viewport
         (generate-new-buffer "Codex Agent @ viewport-level [viewport]")))
    (unwind-protect
        (progn
          (with-current-buffer shell
            (setq major-mode 'agent-shell-mode)
            (setq-local emacsvox-agent-shell-speech-level 'auto))
          (with-current-buffer viewport
            (setq major-mode 'agent-shell-viewport-view-mode)
            (emacsvox-agent-shell--table-navigation-setup)
            (should emacsvox-agent-shell--speech-control-active)
            (should
             (eq (key-binding (kbd "C-c C-q"))
                 #'emacsvox-agent-shell-select-speech-level))
            (should
             (eq (key-binding (kbd "C-c C-S-q"))
                 #'emacsvox-agent-shell-select-background-speech-level))
            (should
             (eq (key-binding (kbd "C-c C-b"))
                 #'emacsvox-agent-shell-speak-source-block))
            (should
             (eq (key-binding (kbd "C-c C-y"))
                 #'emacsvox-agent-shell-copy-source-block))
            (should
             (eq (key-binding (kbd "C-c ]"))
                 #'emacsvox-agent-shell-next-block-of-type))
            (should
             (eq (key-binding (kbd "C-c ["))
                 #'emacsvox-agent-shell-previous-block-of-type))
            (should
             (eq (key-binding (kbd "]"))
                 #'emacsvox-agent-shell-next-block-at-point))
            (should
             (eq (key-binding (kbd "["))
                 #'emacsvox-agent-shell-previous-block-at-point))
            (setq emacsvox-agent-shell--table-navigation-active t)
            (should
             (eq (key-binding (kbd "C-c C-q"))
                 #'emacsvox-agent-shell-select-speech-level))
            (should
             (eq (key-binding (kbd "C-c C-S-q"))
                 #'emacsvox-agent-shell-select-background-speech-level))
            (should
             (equal
              (emacsvox-agent-shell-test--capture-events
                (cl-letf (((symbol-function 'completing-read)
                           (lambda (&rest _) "notify")))
                  (call-interactively
                   #'emacsvox-agent-shell-select-speech-level)))
              '((icon select-object)
                (speak
                 "Agent speech notify for Codex Agent @ viewport-level."))))
            (emacsvox-agent-shell--table-navigation-cleanup)
            (should-not emacsvox-agent-shell--speech-control-active))
          (with-current-buffer shell
            (should (eq emacsvox-agent-shell-speech-level 'notify))))
      (dolist (buffer (list shell viewport))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))

(ert-deftest emacsvox-agent-shell-background-selector-cancels-auto-sessions ()
  "Selecting a quiet background default should cancel only affected queues."
  (let ((foreground (generate-new-buffer "Codex Agent @ selector-front"))
        (background (generate-new-buffer "Codex Agent @ selector-back"))
        (forced (generate-new-buffer "Codex Agent @ selector-forced"))
        background-timer forced-timer selected-level)
    (unwind-protect
        (progn
          (dolist (buffer (list foreground background forced))
            (with-current-buffer buffer
              (setq major-mode 'agent-shell-mode)
              (setq-local emacsvox-agent-shell--pending-bodies
                          (make-hash-table :test #'equal))
              (puthash "1-agent_message_chunk" "Pending"
                       emacsvox-agent-shell--pending-bodies)
              (setq-local emacsvox-agent-shell--pending-speech-qualified-ids
                          '("1-agent_message_chunk"))))
          (with-current-buffer background
            (setq-local emacsvox-agent-shell-speech-level 'auto)
            (setq background-timer (run-with-timer 3600 nil #'ignore))
            (setq-local emacsvox-agent-shell--pending-speech-timer
                        background-timer))
          (with-current-buffer forced
            (setq-local emacsvox-agent-shell-speech-level 'full)
            (setq forced-timer (run-with-timer 3600 nil #'ignore))
            (setq-local emacsvox-agent-shell--pending-speech-timer
                        forced-timer))
          (with-current-buffer foreground
            (should
             (equal
              (emacsvox-agent-shell-test--capture-events
                (cl-letf
                    (((symbol-function 'completing-read)
                      (lambda (&rest _) "quiet"))
                     ((symbol-function 'buffer-list)
                      (lambda (&optional _frame)
                        (list foreground background forced)))
                     ((symbol-function
                       'emacsvox-agent-shell--session-focused-p)
                      (lambda (&optional buffer)
                        (eq (or buffer (current-buffer)) foreground))))
                  (call-interactively
                   #'emacsvox-agent-shell-select-background-speech-level)
                  (setq selected-level
                        emacsvox-agent-shell-background-speech-level)))
              '((icon off)
                (speak "Background agent speech quiet.")))))
          (should (eq selected-level 'quiet))
          (with-current-buffer background
            (should-not emacsvox-agent-shell--pending-speech-timer)
            (should-not emacsvox-agent-shell--pending-speech-qualified-ids)
            (should (= 0 (hash-table-count
                          emacsvox-agent-shell--pending-bodies))))
          (with-current-buffer forced
            (should (eq emacsvox-agent-shell--pending-speech-timer
                        forced-timer))
            (should emacsvox-agent-shell--pending-speech-qualified-ids)
            (should (= 1 (hash-table-count
                          emacsvox-agent-shell--pending-bodies)))))
      (dolist (timer (list background-timer forced-timer))
        (when (timerp timer)
          (cancel-timer timer)))
      (dolist (buffer (list foreground background forced))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))

(ert-deftest emacsvox-agent-shell-session-override-beats-focus-default ()
  "A concrete per-session level should apply in foreground or background."
  (with-temp-buffer
    (setq-local emacsvox-agent-shell-speech-level 'full)
    (let ((emacsvox-agent-shell-background-speech-level 'quiet))
      (cl-letf (((symbol-function
                  'emacsvox-agent-shell--session-focused-p)
                 (lambda (&optional _buffer) nil)))
        (should (eq (emacsvox-agent-shell--effective-speech-level) 'full))))))

(ert-deftest emacsvox-agent-shell-response-level-reduces-focused-chatter ()
  "The default focused level should retain responses and completion only."
  (let ((emacsvox-agent-shell-foreground-speech-level 'response)
        (emacsvox-agent-shell-signal-processing t)
        (emacsvox-agent-shell-speak-tool-calls t))
    (with-temp-buffer
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (let ((emacsvox-agent-shell-foreground-speech-level 'response))
            (emacsvox-agent-shell--speak-content
             "Useful response" 'agent-message)
            (emacsvox-agent-shell--speak-content "Reasoning" 'thought)
            (emacsvox-agent-shell--handle-tool-call-update
             (emacsvox-agent-shell-test--tool-call-event
              "reader" "in_progress" "Read README"))
            (emacsvox-agent-shell--handle-lifecycle-event
             '((:event . input-submitted)))
            (emacsvox-agent-shell--handle-lifecycle-event
             '((:event . turn-complete)
               (:data (:stop-reason . "end_turn"))))))
        '((speak "Useful response")
          (icon task-done)))))))

(ert-deftest emacsvox-agent-shell-background-label-keeps-prompt-private ()
  "Distinguish same-project sessions without speaking their titles."
  (dolist (base '("Claude @ demo" "Claude @ demo<2>"))
    (with-temp-buffer
      (rename-buffer (concat base ": Confidential prompt"))
      (setq major-mode 'agent-shell-mode)
      (setq-local agent-shell--state (list (cons :base-buffer-name base))
                  emacsvox-agent-shell-speech-level 'notify)
      (let ((events
             (emacsvox-agent-shell-test--capture-events
               (cl-letf (((symbol-function 'emacsvox-agent-shell--session-focused-p) #'ignore))
                 (emacsvox-agent-shell--speak-turn-completion
                  '((:event . turn-complete) (:data (:stop-reason . "end_turn"))))
                 (emacsvox-agent-shell--notify-event "Queue paused." '(:role agent-session))))))
        (should (equal (mapcar #'cadr (seq-filter (lambda (e) (eq (car e) 'notify)) events))
                       (list (concat base " finished.") (concat base ". Queue paused.")))))
      (should (string-match-p "Confidential prompt" (emacsvox-agent-shell--session-label))))))

(ert-deftest emacsvox-agent-shell-background-notifies-without-content ()
  "Background sessions should drop pending content and identify completion."
  (let ((buffer (generate-new-buffer "Codex Agent @ background-test"))
        (emacsvox-agent-shell-background-speech-level 'notify)
        (emacsvox-agent-shell-signal-processing t)
        (emacsvox-agent-shell-speak-tool-calls t))
    (unwind-protect
        (with-current-buffer buffer
          (setq major-mode 'agent-shell-mode)
          (setq-local emacsvox-comint-autospeak t)
          (setq-local agent-shell-section-functions
                      '(emacsvox-agent-shell--record-response-section))
          (emacsvox-agent-shell--handle-lifecycle-event
           '((:event . input-submitted)))
          (emacsvox-agent-shell-test--render-response-section
           :namespace-id "1" :block-id "1-agent_message_chunk"
           :body "Do not speak this response")
          (should
           (equal
            (emacsvox-agent-shell-test--capture-events
              (let ((emacsvox-agent-shell-background-speech-level 'notify))
                (cl-letf
                    (((symbol-function
                       'emacsvox-agent-shell--session-focused-p)
                      (lambda (&optional _buffer) nil)))
                  (emacsvox-agent-shell--handle-tool-call-update
                   (emacsvox-agent-shell-test--tool-call-event
                    "reader" "completed" "Read README"))
                  (emacsvox-agent-shell--handle-lifecycle-event
                   '((:event . turn-complete)
                     (:data (:stop-reason . "end_turn")))))))
            '((notify-icon task-done)
              (notify "Codex Agent @ background-test finished."))))
          (should-not emacsvox-agent-shell--pending-section-markers)
          (should-not emacsvox-agent-shell--pending-bodies)
          (should (= 0 (hash-table-count
                        emacsvox-agent-shell--tool-call-status-cache))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest emacsvox-agent-shell-quiet-retains-urgent-background-events ()
  "Quiet sessions should still identify errors and blocking permissions."
  (let ((buffer (generate-new-buffer "Codex Agent @ quiet-test"))
        (emacsvox-agent-shell-background-speech-level 'quiet)
        (emacsvox-agent-shell-signal-processing t)
        (emacsvox-agent-shell-speak-permissions t))
    (unwind-protect
        (with-current-buffer buffer
          (should
           (equal
            (emacsvox-agent-shell-test--capture-events
              (let ((emacsvox-agent-shell-background-speech-level 'quiet))
                (cl-letf
                    (((symbol-function
                       'emacsvox-agent-shell--session-focused-p)
                      (lambda (&optional _buffer) nil)))
                  (emacsvox-agent-shell--handle-lifecycle-event
                   '((:event . error)
                     (:data (:message . "Connection lost"))))
                  (emacsvox-agent-shell--handle-permission-request
                   '((:event . permission-request)
                     (:data (:tool-call-id . "tool-id")
                            (:tool-call
                             (:title . "Run command")
                             (:permission-actions
                              ((:option . "Allow"))))))))))
            '((notify-icon warn-user)
              (notify "Codex Agent @ quiet-test. Agent error: Connection lost")
              (notify-icon warn-user)
              (notify "Codex Agent @ quiet-test. Permission request. Review the operation in Agent Shell.")))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest emacsvox-agent-shell-exceptional-lifecycle-is-spoken ()
  "Exceptional turn completions and ACP errors should be unambiguous."
  (let ((emacsvox-agent-shell-signal-processing t))
    (should
     (equal
      (emacsvox-agent-shell-test--capture-events
        (dolist (event '(((:event . turn-complete)
                          (:data (:stop-reason . "cancelled")))
                         ((:event . turn-complete)
                          (:data (:stop-reason . "max_tokens")))
                         ((:event . turn-complete)
                          (:data (:stop-reason . "max_turn_requests")))
                         ((:event . turn-complete)
                          (:data (:stop-reason . "refusal")))
                         ((:event . turn-complete)
                          (:data (:stop-reason . "agent_shutdown")))
                         ((:event . turn-complete))
                         ((:event . error)
                          (:data (:code . 500)
                                 (:message . "Connection lost.")))))
          (emacsvox-agent-shell--handle-lifecycle-event event)))
      '((icon close-object)
        (speak "Agent turn cancelled.")
        (icon warn-user)
        (speak "Agent stopped: maximum token limit reached.")
        (icon warn-user)
        (speak "Agent stopped: request limit reached.")
        (icon warn-user)
        (speak "Agent refused the request.")
        (icon warn-user)
        (speak "Agent stopped: agent shutdown.")
        (icon warn-user)
        (speak "Agent stopped for an unknown reason.")
        (icon warn-user)
        (speak "Agent error: Connection lost."))))))

(ert-deftest emacsvox-agent-shell-lifecycle-subscription-is-idempotent ()
  "Lifecycle events should subscribe once, dispatch, and clean up."
  (let ((buffer (generate-new-buffer " *agent-shell-lifecycle-test*"))
        (emacsvox-agent-shell-signal-processing t))
    (unwind-protect
        (with-current-buffer buffer
          (setq major-mode 'agent-shell-mode)
          (setq-local agent-shell--state
                      (list (cons :buffer buffer)
                            (cons :event-subscriptions nil)))
          (emacsvox-agent-shell--lifecycle-event-setup)
          (let ((token emacsvox-agent-shell--lifecycle-subscription))
            (emacsvox-agent-shell--lifecycle-event-setup)
            (should (equal token
                           emacsvox-agent-shell--lifecycle-subscription))
            (should (= 1 (length (map-elt
                                  agent-shell--state
                                  :event-subscriptions)))))
          (should
           (equal
            (emacsvox-agent-shell-test--capture-events
              (cl-letf (((symbol-function 'agent-shell--sync-system-sleep)
                         #'ignore))
                (agent-shell--emit-event :event 'input-submitted)
                (agent-shell--emit-event
                 :event 'turn-complete
                 :data '((:stop-reason . "end_turn")))))
            '((icon progress)
              (icon task-done))))
          (emacsvox-agent-shell--lifecycle-event-cleanup)
          (should-not emacsvox-agent-shell--lifecycle-subscription)
          (should-not (map-elt agent-shell--state :event-subscriptions)))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest emacsvox-agent-shell-session-restore-reseeds-completed-answer ()
  "Selecting and restoring a session should replace the prior answer cache."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (setq-local emacsvox-agent-shell--last-completed-answer "Old session"
                emacsvox-agent-shell--latest-turn-outcome 'completed)
    (let ((restored-answer "Restored session answer"))
      (cl-letf
          (((symbol-function
             'emacsvox-agent-shell--rendered-latest-agent-answer)
            (lambda () restored-answer)))
        (emacsvox-agent-shell--handle-lifecycle-event
         '((:event . session-selected)))
        (should-not emacsvox-agent-shell--last-completed-answer)
        (should-not emacsvox-agent-shell--latest-turn-outcome)
        (emacsvox-agent-shell--handle-lifecycle-event
         '((:event . session-restored)))
        (should
         (equal emacsvox-agent-shell--last-completed-answer
                "Restored session answer"))
        (should (eq emacsvox-agent-shell--latest-turn-outcome 'completed))
        (setq restored-answer nil)
        (emacsvox-agent-shell--handle-lifecycle-event
         '((:event . session-selected)))
        (emacsvox-agent-shell--handle-lifecycle-event
         '((:event . session-restored)))
        (should-not emacsvox-agent-shell--last-completed-answer)
        (should-not emacsvox-agent-shell--latest-turn-outcome)))))

(ert-deftest emacsvox-agent-shell-error-discards-partial-response ()
  "Public error feedback should not leave partial response speech pending."
  (let ((emacsvox-agent-shell-signal-processing t))
    (with-temp-buffer
      (setq-local emacsvox-agent-shell--response-turn-active-p t)
      (setq-local emacsvox-agent-shell--pending-bodies
                  (make-hash-table :test #'equal))
      (puthash "1-agent_message_chunk" "Partial response"
               emacsvox-agent-shell--pending-bodies)
      (setq-local emacsvox-agent-shell--pending-speech-qualified-ids
                  '("1-agent_message_chunk"))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (emacsvox-agent-shell--handle-lifecycle-event
           '((:event . error)
             (:data (:message . "Connection lost")))))
        '((icon warn-user)
          (speak "Agent error: Connection lost"))))
      (should-not emacsvox-agent-shell--response-turn-active-p)
      (should-not emacsvox-agent-shell--pending-speech-qualified-ids)
      (should (= 0 (hash-table-count
                    emacsvox-agent-shell--pending-bodies))))))

(ert-deftest emacsvox-agent-shell-cancellation-discards-partial-response ()
  "A cancelled turn should announce its outcome without speaking its partial."
  (let ((emacsvox-agent-shell-signal-processing t))
    (with-temp-buffer
      (setq-local emacsvox-comint-autospeak t)
      (setq-local emacsvox-agent-shell--last-completed-answer
                  "Previous completed answer")
      (setq-local emacsvox-agent-shell--response-turn-active-p t)
      (setq-local emacsvox-agent-shell--pending-bodies
                  (make-hash-table :test #'equal))
      (puthash "1-agent_message_chunk" "Do not speak this partial"
               emacsvox-agent-shell--pending-bodies)
      (setq-local emacsvox-agent-shell--pending-speech-qualified-ids
                  '("1-agent_message_chunk"))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (emacsvox-agent-shell--handle-lifecycle-event
           '((:event . turn-complete)
             (:data (:stop-reason . "cancelled")))))
        '((icon close-object)
          (speak "Agent turn cancelled."))))
      (should-not emacsvox-agent-shell--response-turn-active-p)
      (should (eq emacsvox-agent-shell--latest-turn-outcome 'failed))
      (should
       (equal emacsvox-agent-shell--last-completed-answer
              "Previous completed answer"))
      (should-not emacsvox-agent-shell--pending-speech-qualified-ids)
      (should (= 0 (hash-table-count
                    emacsvox-agent-shell--pending-bodies))))))

(ert-deftest emacsvox-agent-shell-lifecycle-feedback-can-be-disabled ()
  "The lifecycle option should suppress all lifecycle feedback."
  (let ((emacsvox-agent-shell-signal-processing nil))
    (should-not
     (emacsvox-agent-shell-test--capture-events
       (emacsvox-agent-shell--handle-lifecycle-event
        '((:event . input-submitted)))
       (emacsvox-agent-shell--handle-lifecycle-event
        '((:event . error)
          (:data (:message . "Connection lost"))))))))

(ert-deftest emacsvox-agent-shell-tool-fixture-announces-transitions ()
  "Fixture tool transitions should be concise, ordered, and deduplicated."
  (let ((events
         (emacsvox-agent-shell-test--tool-call-events
          "gemini-wrong-output-grouping.traffic"))
        (emacsvox-agent-shell-speak-tool-calls t)
        (emacsvox-agent-shell-tool-output-verbosity 'summary))
    (should (= 6 (length events)))
    (with-temp-buffer
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (dolist (event events)
            (emacsvox-agent-shell--handle-tool-call-update event)))
        '((notify-icon progress)
          (notify "Tool started: search.")
          (notify-icon task-done)
          (notify "Tool completed: search.")
          (notify-icon progress)
          (notify "Tool started: README.org.")
          (notify-icon task-done)
          (notify "Tool completed: README.org.")
          (notify-icon progress)
          (notify "Tool started: acp.el.")
          (notify-icon task-done)
          (notify "Tool completed: acp.el.")))))))

(ert-deftest emacsvox-agent-shell-tool-status-policy-uses-semantic-cues ()
  "Tool lifecycle states resolve their default cues through aural policy."
  (let ((emacsvox-aural-active-scheme 'default)
        (emacsvox-aural-user-rules nil)
        (emacsvox-aural-session-rules nil)
        (emacsvox-aural-buffer-rules nil)
        (emacsvox-aural-enabled-feature-fragments nil)
        (emacsvox-aural--current-rules-cache
         (make-hash-table :test #'equal)))
    (dolist
        (entry '((pending . item)
                 (in-progress . progress)
                 (completed . task-done)
                 (failed . warn-user)))
      (let* ((status (car entry))
             (plan
              (emacsvox-aural-resolve-active
               (emacsvox-agent-shell--presentation-facts
                'agent-tool 'agent-tool-status-changed nil
                (list :agent-tool-status status))
               '(:module agent-shell :mode agent-shell-mode
                 :occasion notification)))
             (cue
              (seq-find
               (lambda (action)
                 (eq (emacsvox-aural-action-kind action) 'cue))
               (emacsvox-aural-render-plan-before plan))))
        (should cue)
        (should
         (eq (emacsvox-aural-action-cue cue) (cdr entry)))))))

(ert-deftest emacsvox-agent-shell-tool-status-verbosity-is-icon-only ()
  "Status verbosity should cue each real status without speaking titles."
  (let ((emacsvox-agent-shell-speak-tool-calls t)
        (emacsvox-agent-shell-tool-output-verbosity 'status))
    (with-temp-buffer
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (dolist (entry '(("pending" "one")
                           ("in_progress" "two")
                           ("completed" "three")
                           ("failed" "four")))
            (emacsvox-agent-shell--handle-tool-call-update
             (emacsvox-agent-shell-test--tool-call-event
              (cadr entry) (car entry) (cadr entry))))
          (emacsvox-agent-shell--handle-tool-call-update
           (emacsvox-agent-shell-test--tool-call-event
            "future" "waiting_for_agent" "Future status")))
        '((notify-icon item)
          (notify-icon progress)
          (notify-icon task-done)
          (notify-icon warn-user)))))))

(ert-deftest emacsvox-agent-shell-progress-skips-growing-tool-output ()
  "Repeated progress updates should track status without reading their output."
  (dolist (verbosity '(status summary full))
    (with-temp-buffer
      (let ((emacsvox-agent-shell-tool-output-verbosity verbosity))
        (cl-letf (((symbol-function 'emacsvox-agent-shell--tool-output-text)
                   (lambda (&rest _) (ert-fail "Inspected unfinished output"))))
          (emacsvox-agent-shell-test--capture-events
            (dolist (text '("First" "First and second"))
              (emacsvox-agent-shell--handle-tool-call-update
               (emacsvox-agent-shell-test--tool-call-event
                "build" "in_progress" "Build" text)))))
        (should (equal "in_progress"
                       (gethash "build" emacsvox-agent-shell--tool-call-status-cache)))))))

(ert-deftest emacsvox-agent-shell-terminal-output-survives-verbosity-change ()
  "Switching to full speech should announce only a change to completed output."
  (with-temp-buffer
    (let ((emacsvox-agent-shell-tool-output-verbosity 'summary))
      (cl-flet ((complete (text)
                  (emacsvox-agent-shell--handle-tool-call-update
                   (emacsvox-agent-shell-test--tool-call-event
                    "build" "completed" "Build" text))))
        (emacsvox-agent-shell-test--capture-events (complete "First result"))
        (setq emacsvox-agent-shell-tool-output-verbosity 'full)
        (should-not (emacsvox-agent-shell-test--capture-events
                      (complete "First result")))
        (should (member '(notify "Tool completed: Build. Output: Updated result")
                        (emacsvox-agent-shell-test--capture-events
                          (complete "Updated result"))))))))

(ert-deftest emacsvox-agent-shell-tool-full-verbosity-speaks-output ()
  "Full verbosity should speak terminal text after its status summary."
  (let ((emacsvox-agent-shell-speak-tool-calls t)
        (emacsvox-agent-shell-tool-output-verbosity 'full))
    (with-temp-buffer
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (dolist
              (event
               (list
                (emacsvox-agent-shell-test--tool-call-event
                 "calculator" "in_progress" "Calculate total")
                (emacsvox-agent-shell-test--tool-call-event
                 "calculator" "completed" "Calculate total"
                 '[((type . "content")
                    (content (type . "text") (text . "Total: 42")))])
                (emacsvox-agent-shell-test--tool-call-event
                 "compiler" "failed" "Compile project"
                 '[((type . "content")
                    (content (type . "text")
                             (text . "Undefined function")))])
                (emacsvox-agent-shell-test--tool-call-event
                 "shell" "completed" "Run command"
                 nil nil "stdout\nstderr\n")))
            (emacsvox-agent-shell--handle-tool-call-update event)))
        '((notify-icon progress)
          (notify "Tool started: Calculate total.")
          (notify-icon task-done)
          (notify "Tool completed: Calculate total. Output: Total: 42")
          (notify-icon warn-user)
          (notify
           "Tool failed: Compile project. Output: Undefined function")
          (notify-icon task-done)
          (notify
           "Tool completed: Run command. Output: stdout\nstderr")))))))

(ert-deftest emacsvox-agent-shell-tool-updates-speak-once-per-status ()
  "Repeated streaming updates should not repeat an unchanged tool status."
  (let ((event
         (emacsvox-agent-shell-test--tool-call-event
          "reader" "in_progress" "Read README"))
        (emacsvox-agent-shell-speak-tool-calls t)
        (emacsvox-agent-shell-tool-output-verbosity 'summary))
    (with-temp-buffer
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (emacsvox-agent-shell--handle-tool-call-update event)
          (emacsvox-agent-shell--handle-tool-call-update event))
        '((notify-icon progress)
          (notify "Tool started: Read README."))))
      (should (= 1 (hash-table-count
                    emacsvox-agent-shell--tool-call-status-cache))))))

(ert-deftest emacsvox-agent-shell-tool-subscription-cleans-state ()
  "Tool subscriptions and status state should install and clean up once."
  (let ((buffer (generate-new-buffer " *agent-shell-tool-test*"))
        (emacsvox-agent-shell-speak-tool-calls t)
        (emacsvox-agent-shell-tool-output-verbosity 'summary))
    (unwind-protect
        (with-current-buffer buffer
          (setq major-mode 'agent-shell-mode)
          (setq-local agent-shell--state
                      (list (cons :buffer buffer)
                            (cons :event-subscriptions nil)))
          (emacsvox-agent-shell--tool-call-event-setup)
          (let ((token emacsvox-agent-shell--tool-call-subscription))
            (emacsvox-agent-shell--tool-call-event-setup)
            (should (equal token
                           emacsvox-agent-shell--tool-call-subscription))
            (should (= 1 (length (map-elt
                                  agent-shell--state
                                  :event-subscriptions)))))
          (should
           (equal
            (emacsvox-agent-shell-test--capture-events
              (cl-letf (((symbol-function 'agent-shell--sync-system-sleep)
                         #'ignore))
                (agent-shell--emit-event
                 :event 'tool-call-update
                 :data
                 (map-elt
                  (emacsvox-agent-shell-test--tool-call-event
                   "reader" "completed" "Read README")
                  :data))))
            '((notify-icon task-done)
              (notify "Tool completed: Read README."))))
          (should (= 1 (hash-table-count
                        emacsvox-agent-shell--tool-call-status-cache)))
          (let ((emacsvox-agent-shell-signal-processing nil))
            (emacsvox-agent-shell--handle-lifecycle-event
             '((:event . turn-complete)
               (:data (:stop-reason . "end_turn")))))
          (should (= 0 (hash-table-count
                        emacsvox-agent-shell--tool-call-status-cache)))
          (emacsvox-agent-shell--tool-call-event-cleanup)
          (should-not emacsvox-agent-shell--tool-call-subscription)
          (should-not emacsvox-agent-shell--tool-call-status-cache)
          (should-not (map-elt agent-shell--state :event-subscriptions)))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest emacsvox-agent-shell-tool-feedback-can-be-disabled ()
  "Disabling tool speech should retain status state without feedback."
  (let ((emacsvox-agent-shell-speak-tool-calls nil))
    (with-temp-buffer
      (should-not
       (emacsvox-agent-shell-test--capture-events
         (emacsvox-agent-shell--handle-tool-call-update
          (emacsvox-agent-shell-test--tool-call-event
           "reader" "in_progress" "Read README"))))
      (should (= 1 (hash-table-count
                    emacsvox-agent-shell--tool-call-status-cache))))))

(ert-deftest emacsvox-agent-shell-permission-button-feedback-is-semantic ()
  "Focused permission feedback should include choice position and key."
  (with-temp-buffer
    (emacsvox-agent-shell-test--insert-permission-buttons)
    (goto-char (point-min))
    (should (agent-shell-next-permission-button))
    (should
     (equal
      (emacsvox-agent-shell-test--capture-events
        (emacsvox-agent-shell--permission-button-feedback))
      '((icon item)
        (speak "Allow, choice 1 of 3. Press Return or y."))))
    (should (agent-shell-next-permission-button))
    (should
     (equal
      (emacsvox-agent-shell-test--capture-events
        (emacsvox-agent-shell--permission-button-feedback))
      '((icon item)
        (speak "Reject, choice 2 of 3. Press Return or n."))))))

(ert-deftest emacsvox-agent-shell-permission-adjacent-text-buttons ()
  "Speak only the focused choice when permissions use standard text buttons."
  (with-temp-buffer
    ;; Agent Shell 1.1.12 marks just the key inside each text button.
    (dolist (label '(" Allow (y) " " Reject (n) "))
      (insert-text-button label)
      (put-text-property (- (point) 3) (- (point) 2)
                         'agent-shell-permission-button t))
    (goto-char (point-min))
    (should (agent-shell-next-permission-button))
    (should (agent-shell-next-permission-button))
    (should
     (equal
      (emacsvox-agent-shell-test--capture-events
        (emacsvox-agent-shell--permission-button-feedback))
      '((icon item)
        (speak "Reject, choice 2 of 2. Press Return or n."))))))

(ert-deftest emacsvox-agent-shell-permission-navigation-silences-duplicate-sensor-hints ()
  "Permission navigation keeps the visual hint without a second speech stream."
  (require 'emacsvox-advice)
  (dolist (mode '(agent-shell-mode agent-shell-viewport-view-mode))
    (dolist (case '(("TAB" nil "Allow" "y" 1)
                    ("<backtab>" t "Always Allow" "!" 3)))
      (save-window-excursion
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (insert "before\n")
          (emacsvox-agent-shell-test--insert-permission-buttons)
          (insert "\nafter\n")
          (setq major-mode mode)
          (use-local-map (if (eq mode 'agent-shell-mode) agent-shell-mode-map
                          agent-shell-viewport-view-mode-map))
          (setq emacsvox-agent-shell--speech-control-active t)
          (cursor-sensor-mode 1)
          (emacsvox-agent-shell--vertical-toggle-hint-setup)
          (setq-local ems--message-filter "Decrypting")
          (goto-char (if (nth 1 case) (point-max) (point-min)))
          (cursor-sensor--detect)
          (let ((emacsvox-speak-messages t)
                (emacsvox-last-message "")
                (inhibit-message nil)
                (real-message (symbol-function 'message))
                (real-current-message (symbol-function 'current-message))
                echoed events)
            (setq events
                  (emacsvox-agent-shell-test--capture-events
                    (cl-letf (((symbol-function 'current-message)
                               (lambda () (if (display-graphic-p)
                                              (funcall real-current-message)
                                            echoed)))
                              ((symbol-function 'message)
                               (lambda (&rest arguments)
                                 (if (display-graphic-p)
                                     (let ((executing-kbd-macro nil))
                                       (apply real-message arguments)
                                       (setq echoed (funcall real-current-message)))
                                   (emacsvox--message-around
                                    (lambda (format-string &rest args)
                                      (setq echoed (apply #'format-message format-string args)))
                                    arguments))))
                              ((symbol-function 'set-transient-map) #'ignore))
                      (execute-kbd-macro (kbd (car case)))
                      (should (equal echoed (format "Press RET or %s to %s" (nth 3 case) (nth 2 case))))
                      (should (equal ems--message-filter "Decrypting"))
                      (message "Agent needs approval"))))
            (should (equal (seq-filter (lambda (event) (eq (car event) 'notify)) events)
                           '((notify "Agent needs approval"))))
            (should (equal (seq-filter (lambda (event) (eq (car event) 'speak)) events)
                           (list (list 'speak (format "%s, choice %d of 3. Press Return or %s."
                                                     (nth 2 case) (nth 4 case) (nth 3 case))))))))))))

(ert-deftest emacsvox-agent-shell-permission-and-item-feedback-is-native ()
  "Permission choices and ordinary item moves use native submissions."
  (with-temp-buffer
    (emacsvox-agent-shell-test--insert-permission-buttons)
    (goto-char (point-min))
    (should (agent-shell-next-permission-button))
    (let ((presentations
           (emacsvox-agent-shell-test--capture-presentations
             (emacsvox-agent-shell--permission-button-feedback))))
      (should (= 1 (length presentations)))
      (should (eq (caar presentations) 'submit))
      (should
       (eq (plist-get (nth 2 (car presentations)) :role)
           'permission-request))
      (should (eq (nth 3 (car presentations)) 'agent-shell))
      (should (eq (nth 4 (car presentations)) 'navigation))))
  (with-temp-buffer
    (insert "first item\nsecond item\n")
    (goto-char (point-min))
    (let ((presentations
           (emacsvox-agent-shell-test--capture-presentations
             (cl-letf (((symbol-function 'ems-interactive-p)
                        (lambda (function)
                          (eq function 'agent-shell-next-item))))
               (emacsvox-agent-shell--next-item-around
                (lambda (&rest _) (forward-line 1)))))))
      (should (= 1 (length presentations)))
      (should (eq (caar presentations) 'submit))
      (should (equal (nth 1 (car presentations)) "second item"))
      (should (eq (nth 3 (car presentations)) 'agent-shell))
      (should (eq (nth 4 (car presentations)) 'navigation)))))

(ert-deftest emacsvox-agent-shell-link-opening-announces-file-buffer ()
  "Return announces each file type once, including an already displayed file."
  (require 'emacsvox-advice)
  (dolist (mode '(agent-shell-mode agent-shell-viewport-view-mode))
    (dolist (extension '(".md" ".txt" ".el"))
      (dolist (already-displayed '(nil t))
        (let ((file (make-temp-file "emacsvox-agent-link-" nil extension
                                    "First line\nTarget line\nLast line\n")))
          (unwind-protect
              (save-window-excursion
                (with-temp-buffer
                  (switch-to-buffer (current-buffer))
                  (delete-other-windows)
                  (setq major-mode mode)
                  (when already-displayed
                    (set-window-buffer (split-window-right)
                                       (find-file-noselect file)))
                  (insert (format "[Target](%s#L2)" file))
                  (agent-shell-markdown-replace-markup :complete t)
                  (goto-char (point-min))
                  (should (eq (key-binding (kbd "RET"))
                              'agent-shell-markdown-open-link-at-point))
                  (let ((events
                         (emacsvox-agent-shell-test--capture-events
                           (call-interactively (key-binding (kbd "RET"))))))
                    (should (equal (buffer-file-name) file))
                    (should (eq (window-buffer (selected-window)) (current-buffer)))
                    (should (= (line-number-at-pos) 2))
                    (should
                     (equal (seq-filter (lambda (event) (eq (car event) 'speak)) events)
                            (list (list 'speak (buffer-name))))))))
            (when-let* ((buffer (get-file-buffer file))) (kill-buffer buffer))
            (delete-file file)))))))

(ert-deftest emacsvox-agent-shell-link-opening-browser-destination ()
  "Announce an Emacs browser buffer, but keep an external handoff silent."
  (dolist (mode '(agent-shell-mode agent-shell-viewport-view-mode))
    (dolist (in-emacs '(nil t))
      (save-window-excursion
        (with-temp-buffer
          (let ((source (current-buffer))
                (destination (generate-new-buffer "*Agent link browser*")))
            (unwind-protect
                (progn
                  (switch-to-buffer source)
                  (setq major-mode mode)
                  (insert "[Website](https://example.invalid/)")
                  (agent-shell-markdown-replace-markup :complete t)
                  (goto-char (point-min))
                  (cl-letf (((symbol-function 'browse-url)
                             (lambda (url &rest _)
                               (should (equal url "https://example.invalid/"))
                               (when in-emacs (switch-to-buffer destination))
                               'browser-result)))
                    (should
                     (equal
                      (seq-filter
                       (lambda (event) (eq (car event) 'speak))
                       (emacsvox-agent-shell-test--capture-events
                         (should (eq (call-interactively (key-binding (kbd "RET")))
                                     'browser-result))))
                      (when in-emacs (list (list 'speak (buffer-name destination))))))))
              (kill-buffer destination))))))))

(ert-deftest emacsvox-agent-shell-link-opening-programmatic-and-other-modes ()
  "Only an interactive link opened from an Agent Shell view owns feedback."
  (save-window-excursion
    (with-temp-buffer
      (let ((source (current-buffer))
            (destination (generate-new-buffer "*Programmatic link target*")))
        (unwind-protect
            (dolist (mode '(agent-shell-mode fundamental-mode))
              (switch-to-buffer source)
              (setq major-mode mode)
              (erase-buffer)
              (insert "[Website](https://example.invalid/)")
              (agent-shell-markdown-replace-markup :complete t)
              (goto-char (point-min))
              (cl-letf (((symbol-function 'browse-url)
                         (lambda (&rest _) (switch-to-buffer destination))))
                (should-not
                 (seq-filter
                  (lambda (event) (eq (car event) 'speak))
                  (emacsvox-agent-shell-test--capture-events
                    (if (eq mode 'agent-shell-mode)
                        (agent-shell-markdown-open-link-at-point)
                      (call-interactively (key-binding (kbd "RET")))))))))
          (kill-buffer destination))))))

(ert-deftest emacsvox-agent-shell-link-opening-error-stays-silent ()
  "A failed link action retains its error without announcing a destination."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (insert "No link here")
    (should-not
     (seq-filter
      (lambda (event) (eq (car event) 'speak))
      (emacsvox-agent-shell-test--capture-events
        (should-error (call-interactively #'agent-shell-markdown-open-link-at-point)
                      :type 'user-error))))))

(ert-deftest emacsvox-agent-shell-actionable-items-are-semantic ()
  "Links, images, and source controls should announce labels, not chrome."
  (with-temp-buffer
    (insert "[docs](https://example.com)")
    (agent-shell-markdown-replace-markup)
    (goto-char (point-min))
    (should
     (equal
      (emacsvox-agent-shell-test--capture-events
        (emacsvox-agent-shell--semantic-item-feedback))
      '((icon item)
        (speak "docs, link. Press Return to open."))))
    (should (string-match-p ems--message-filter
                            "Press RET to open in browser"))
    (emacsvox-agent-shell--restore-message-filter))
  (with-temp-buffer
    (insert "![diagram](https://example.com/diagram.png)")
    (agent-shell-markdown-replace-markup :complete t)
    (goto-char (point-min))
    (should
     (equal
      (emacsvox-agent-shell-test--capture-events
        (emacsvox-agent-shell--semantic-item-feedback))
      '((icon item)
        (speak "diagram, image. Press Return to open."))))
    (emacsvox-agent-shell--restore-message-filter))
  (with-temp-buffer
    (insert "architecture diagram")
    (add-text-properties
     (point-min) (point-max)
     '(display (image :type png) help-echo "Open image"))
    (goto-char (point-min))
    (should
     (equal
      (emacsvox-agent-shell-test--capture-events
        (emacsvox-agent-shell--semantic-item-feedback))
      '((icon item)
        (speak
         "architecture diagram, image. Press Return to open image; plus, minus, or zero to resize."))))
    (should (string-match-p ems--message-filter
                            "Press RET to open image, +/-/0 to resize"))
    (emacsvox-agent-shell--restore-message-filter))
  (emacsvox-agent-shell-test--with-rendered-source-blocks
    (goto-char (point-min))
    (search-forward "⧉")
    (backward-char)
    (should
     (equal
      (emacsvox-agent-shell-test--capture-events
        (emacsvox-agent-shell--semantic-item-feedback))
      '((icon item)
        (speak
         "elisp source block, 2 lines. Press Return to copy."))))
    (should (string-match-p ems--message-filter "Press RET to copy"))
    (emacsvox-agent-shell--restore-message-filter)))

(ert-deftest emacsvox-agent-shell-blockquote-item-navigation ()
  "Item movement announces the quote and keeps nested links actionable."
  (dolist (mode '(agent-shell-mode agent-shell-viewport-view-mode))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (setq major-mode mode)
        (use-local-map (symbol-value (intern (format "%s-map" mode))))
        (insert "before\n> Quoted words\n> see [details](https://example.org)\nafter\n")
        (agent-shell-markdown-replace-markup :complete t)
        (goto-char (point-min))
        (let ((quote-feedback "Blockquote. Press Return to copy. Quoted words")
              (link-feedback "details, link. Press Return to open."))
          (dolist (step `(("n" ,quote-feedback agent-shell-markdown-copy-blockquote-at-point)
                          ("n" ,link-feedback agent-shell-markdown-open-link-at-point)
                          ("p" ,quote-feedback agent-shell-markdown-copy-blockquote-at-point)))
            (let* ((events (emacsvox-agent-shell-test--capture-events
                             (execute-kbd-macro (kbd (car step)))))
                   (speech (seq-filter (lambda (event) (eq (car event) 'speak)) events)))
              (should (equal (mapcar #'cadr speech) (list (nth 1 step))))
              (should (eq (key-binding (kbd "RET")) (nth 2 step))))))))))

(ert-deftest emacsvox-agent-shell-link-actions-preserve-other-hint-details ()
  "Older hints and descriptive colons remain audible; URLs stay inspectable."
  (dolist (case '(("Open in browser" . "open in browser")
                  ("Open in browser: https://example.com/path:part."
                   . "open in browser")
                  ("Open in browser: external documentation"
                   . "open in browser: external documentation")))
    (with-temp-buffer
      (insert "[docs](https://example.com/path:part.)")
      (agent-shell-markdown-replace-markup)
      (goto-char (point-min))
      (put-text-property (point-min) (point-max) 'help-echo (car case))
      (should
       (equal (emacsvox-agent-shell-test--capture-events
                (emacsvox-agent-shell--semantic-item-feedback))
              (list '(icon item)
                    (list 'speak (format "docs, link. Press Return to %s."
                                         (cdr case))))))
      (should (equal (get-text-property (point) 'help-echo) (car case)))
      (should (equal (get-text-property (point) 'agent-shell-markdown-url)
                     "https://example.com/path:part."))
      (emacsvox-agent-shell--restore-message-filter))))

(ert-deftest emacsvox-agent-shell-actionable-items-speak-in-both-views ()
  "Shell and viewport item movement should share semantic link feedback."
  (dolist
      (case
       '((emacsvox-agent-shell--next-item-around
          agent-shell-next-item agent-shell-mode forward)
         (emacsvox-agent-shell--previous-item-around
          agent-shell-previous-item agent-shell-mode backward)
         (emacsvox-agent-shell--viewport-next-item-around
          agent-shell-viewport-next-item
          agent-shell-viewport-view-mode forward)
         (emacsvox-agent-shell--viewport-previous-item-around
          agent-shell-viewport-previous-item
          agent-shell-viewport-view-mode backward)))
    (with-temp-buffer
      (insert "before\n[docs](https://example.com)\nafter\n")
      (agent-shell-markdown-replace-markup)
      (let ((destination
             (save-excursion
               (goto-char (point-min))
               (search-forward "docs")
               (match-beginning 0))))
        (setq major-mode (nth 2 case))
        (goto-char
         (if (eq (nth 3 case) 'forward) (point-min) (point-max)))
        (should
         (equal
          (emacsvox-agent-shell-test--capture-events
            (cl-letf (((symbol-function 'ems-interactive-p)
                       (lambda (function) (eq function (nth 1 case)))))
              (funcall (nth 0 case)
                       (lambda (&rest _) (goto-char destination)))))
          '((icon item)
            (speak "docs, link. Press Return to open."))))))))

(ert-deftest emacsvox-agent-shell-permission-button-advice-observes-boundary ()
  "Interactive choice navigation should speak moves but not failed moves."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (emacsvox-agent-shell-test--insert-permission-buttons)
    (goto-char (point-min))
    (should
     (equal
      (emacsvox-agent-shell-test--capture-events
        (call-interactively #'agent-shell-next-permission-button))
      '((icon item)
        (speak "Allow, choice 1 of 3. Press Return or y."))))
    (ignore
     (emacsvox-agent-shell-test--capture-events
       (call-interactively #'agent-shell-next-permission-button)
       (call-interactively #'agent-shell-next-permission-button)))
    (should-not
     (emacsvox-agent-shell-test--capture-events
       (call-interactively #'agent-shell-next-permission-button)))
    (should
     (equal
      (emacsvox-agent-shell-test--capture-events
        (call-interactively #'agent-shell-previous-permission-button))
      '((icon item)
        (speak "Reject, choice 2 of 3. Press Return or n."))))))

(ert-deftest emacsvox-agent-shell-item-navigation-skips-empty-lines ()
  "Item navigation should not submit an empty terminal line."
  (with-temp-buffer
    (insert "last item\n")
    (goto-char (point-min))
    (should-not
     (emacsvox-agent-shell-test--capture-presentations
       (cl-letf (((symbol-function 'ems-interactive-p)
                  (lambda (function)
                    (eq function 'agent-shell-next-item))))
         (emacsvox-agent-shell--next-item-around
          (lambda (&rest _) (goto-char (point-max)))))))))

(ert-deftest emacsvox-agent-shell-session-controls-wait-for-success ()
  "Model and mode controls announce updated state only after success."
  (let ((major-mode 'agent-shell-mode)
        (state '(:model "o3" :mode "Approve for me"))
        callback
        original-callback-ran)
    (cl-letf (((symbol-function 'ems-interactive-p)
               (lambda (&rest _) t))
              ((symbol-function 'emacsvox-agent-shell--header-state)
               (lambda (&optional _) state)))
      (dolist
          (case
           '((emacsvox-agent-shell--set-session-model-around
              (:model "o4" :mode "Approve for me") "Model o4.")
             (emacsvox-agent-shell--set-session-mode-around
              (:model "o3" :mode "Full access")
              "Session mode Full access.")
             (emacsvox-agent-shell--cycle-session-mode-around
              (:model "o3" :mode "Plan") "Session mode Plan.")))
        (setq state '(:model "o3" :mode "Approve for me")
              callback nil
              original-callback-ran nil)
        (should-not
         (emacsvox-agent-shell-test--capture-presentations
           (funcall
            (car case)
            (lambda (&optional on-success)
              (setq callback on-success))
            (lambda () (setq original-callback-ran t)))))
        (should (functionp callback))
        (setq state (nth 1 case))
        (let ((presentations
               (emacsvox-agent-shell-test--capture-presentations
                 (funcall callback))))
          (should original-callback-ran)
          (should (= 1 (length presentations)))
          (should (eq (caar presentations) 'submit))
          (should (equal (nth 1 (car presentations)) (nth 2 case)))
          (should
           (eq (plist-get (nth 2 (car presentations)) :role)
               'agent-session))
          (should (eq (nth 3 (car presentations)) 'agent-shell))
          (should (eq (nth 4 (car presentations)) 'state-change)))))))

(ert-deftest emacsvox-agent-shell-programmatic-session-controls-are-unchanged ()
  "Programmatic session controls should retain callbacks without speech."
  (let ((original-callback #'ignore)
        received)
    (cl-letf (((symbol-function 'ems-interactive-p)
               (lambda (&rest _) nil)))
      (should
       (eq
        (emacsvox-agent-shell--set-session-mode-around
         (lambda (&rest arguments)
           (setq received arguments)
           'unchanged)
         original-callback)
        'unchanged))
      (should (equal received (list original-callback))))))

(ert-deftest emacsvox-agent-shell-block-locations-are-semantic ()
  "Transcript locations should expose semantic types in buffer order."
  (emacsvox-agent-shell-test--with-semantic-blocks
    (should
     (equal
      (mapcar
       (lambda (location) (plist-get location :type))
       (emacsvox-agent-shell--block-locations))
      '(user-prompt agent-response activity-group thought tool-call plan
                    permission error agent-response)))))

(ert-deftest emacsvox-agent-shell-block-jumps-use-native-submissions ()
  "Successful and failed non-table jumps should submit native feedback."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (insert "target")
    (let ((target
          '(:position 1 :end 7 :type thought :label "Thinking"
             :body "Inspect constraints"))
          captured
          direct-output)
      (cl-letf
          (((symbol-function
             'emacsvox-agent-shell--block-location-in-direction)
            (lambda (&rest _) target))
           ((symbol-function 'emacsvox-agent-shell--expand-block-parent)
            #'ignore)
           ((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (push (cons content arguments) captured)))
           ((symbol-function 'emacsvox-icon)
            (lambda (&rest _) (push 'icon direct-output)))
           ((symbol-function 'tts-speak)
            (lambda (&rest _) (push 'speech direct-output))))
        (emacsvox-agent-shell--jump-block-of-type 'thought 'forward)
        (setq target nil)
        (emacsvox-agent-shell--jump-block-of-type 'thought 'backward))
      (should-not direct-output)
      (setq captured (nreverse captured))
      (should
       (equal
        (mapcar #'car captured)
        '("Thinking. Inspect constraints"
          "No earlier thought or reasoning block.")))
      (dolist (entry captured)
        (let ((arguments (cdr entry)))
          (should (eq (plist-get arguments :module) 'agent-shell))
          (should (eq (plist-get arguments :occasion) 'navigation))
          (should
           (= (length
               (plist-get arguments :compatibility-actions))
              1)))))))

(defun emacsvox-agent-shell-test--mark-words ()
  "Apply current speech marks to words in a rendered answer."
  (save-excursion
    (let ((inhibit-read-only t))
      (pcase-dolist (`(,word ,key ,value)
                     '(("Pears" secret t) ("Muted" personality inaudible)
                       ("Mask" emacsvox-aural--password-source concealed)
                       ("Fern" invisible t)))
        (goto-char (point-min))
        (while (search-forward word nil t)
          (let ((start (- (point) (length word))))
            (if (eq value 'concealed)
                (put-text-property start (point) key value)
              (overlay-put (make-overlay start (point)) key value))))))))

(ert-deftest emacsvox-agent-shell-item-navigation-protects-labels-and-quotes ()
  "Read the visible label once, even if a mouse hint repeats the raw path."
  (require 'emacsvox-test-speech)
  (dolist (mode '(agent-shell-mode agent-shell-viewport-view-mode))
    (dolist (kind '(link quote image document))
      (save-window-excursion
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (setq major-mode mode)
          (use-local-map (symbol-value (intern (format "%s-map" mode))))
          (let ((label "Apple Pears Muted Mask Fern Lime")
                (voice-lock-mode t))
            (insert "before\n")
            (pcase kind
              ('link (insert "[" label "](https://example.invalid/Plum)"))
              ('quote (insert "> " label))
              (_ (insert (propertize
                          label 'display '(image :type png)
                          'agent-shell-markdown-image-document (eq kind 'document)
                          'help-echo (concat "Open: " label)))))
            (insert "\nafter\n")
            (when (memq kind '(link quote))
              (agent-shell-markdown-replace-markup :complete t))
            (setq-local emacsvox-agent-shell--speech-control-active t)
            (emacsvox-agent-shell-test--mark-words)
            (cl-letf (((symbol-function 'set-transient-map) #'ignore))
              (dolist (key (pcase kind
                             ('link '("n" "p" "l" "L"))
                             ('quote '("n" "p"))
                             (_ '(nil))))
                (goto-char (point-min))
                (cond ((null key) (forward-line 1))
                      ((member key '("p" "L")) (goto-char (point-max))))
                (let* ((command (if key (key-binding (kbd key))
                                  (lambda () (interactive)
                                    (emacsvox-agent-shell--semantic-item-feedback))))
                       (out (unwind-protect (emacsvox-test--command-output command)
                              (emacsvox-agent-shell--restore-message-filter)))
                       (wire (car out)))
                  (emacsvox-test--check-live-only out "Pears")
                  (should (= 2 (length (split-string wire "Apple"))))
                  (should (string-search "hidden password" wire))
                  (should (string-search "Lime" wire))
                  (should-not (string-match-p "Muted\\|Mask\\|Fern\\|Plum" wire)))))))))))

(ert-deftest emacsvox-agent-shell-block-previews-protect-current-labels-and-bodies ()
  "Keep protected words out of full and shortened navigation records."
  (require 'emacsvox-test-speech)
  (dolist (type '(agent-response user-prompt tool-call heading))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (insert "start\n")
        (let ((words "Apple Pears Muted Mask Fern Lime"))
          (pcase type
            ('heading (insert "# " words "\n") (agent-shell-markdown-replace-markup))
            ('user-prompt
             (insert (propertize "Agent> " 'font-lock-face 'agent-shell-prompt)
                     words (propertize "\n" 'shell-maker--marker t)))
            ('agent-response
             (agent-shell-ui-update-fragment
              (agent-shell-ui-make-fragment-model
               :namespace-id "turn" :block-id "1-agent_message_chunk" :body words)
              :navigation 'never :expanded t))
            ('tool-call
             (agent-shell-ui-update-fragment
              (agent-shell-ui-make-fragment-model
               :namespace-id "turn" :block-id "tool-1" :label-left "completed"
               :label-right words :group-id "activity" :group-label "Activity"
               :body "Public body")
              :navigation 'never :expanded t))))
        (setq major-mode 'agent-shell-mode)
        (emacsvox-agent-shell-test--mark-words)
        (cl-letf (((symbol-function 'set-transient-map) #'ignore)
                  ((symbol-function 'emacsvox-agent-shell--read-block-type)
                   (lambda (&rest _) type)))
          (dolist (emacsvox-agent-shell-block-navigation-max-characters '(nil 22))
            (goto-char (point-min))
            (let* ((voice-lock-mode t)
                   (out (emacsvox-test--command-output
                         #'emacsvox-agent-shell-next-block-of-type))
                   (wire (car out)))
              (emacsvox-test--check-live-only out "Pears")
              (should (string-search "Apple" wire))
              (should-not (string-match-p "Muted\\|Mask\\|Fern" wire))
              (if (and emacsvox-agent-shell-block-navigation-max-characters
                       (not (eq type 'tool-call)))
                  (should (string-search "truncated" wire))
                (should (string-search "hidden password" wire))
                (should (string-search "Lime" wire))))))))))

(ert-deftest emacsvox-agent-shell-block-jumps-bound-body-previews ()
  "Semantic navigation should bound large bodies at the configured limit."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (insert "target")
    (let ((emacsvox-agent-shell-block-navigation-max-characters 32)
          (target
           (list :position 1 :end 7 :type 'agent-response
                 :body (make-string 50000 ?x)))
          spoken)
      (cl-letf
          (((symbol-function
             'emacsvox-agent-shell--block-location-in-direction)
            (lambda (&rest _) target))
           ((symbol-function 'emacsvox-agent-shell--expand-block-parent)
            #'ignore)
           ((symbol-function 'emacsvox-agent-shell--submit-text-feedback)
            (lambda (content &rest _) (setq spoken content)))
           ((symbol-function 'tts-stop) #'ignore))
        (emacsvox-agent-shell--jump-block-of-type
         'agent-response 'forward))
      (should
       (equal spoken
              (concat
               (make-string 32 ?x)
               " [block truncated; 49968 characters omitted]"))))))

(ert-deftest emacsvox-agent-shell-block-body-limit-uses-word-boundary ()
  "Bounded block navigation should avoid cutting an ordinary word."
  (let ((emacsvox-agent-shell-block-navigation-max-characters 18))
    (should
     (equal
      (emacsvox-agent-shell--block-navigation-body-text
       "alpha beta gamma delta")
      "alpha beta gamma [block truncated; 6 characters omitted]"))))

(ert-deftest emacsvox-agent-shell-long-block-preview-matches-visible-speech ()
  "Chunk boundaries preserve visible words, presentation facts and the omission count."
  (with-temp-buffer
    (insert (propertize "First" 'emacsvox-aural-facts '(:role heading)) "\n"
            (make-string 4090 ?x) "  \n\t"
            (propertize "hidden" 'invisible t) "next  "
            (propertize (make-string 5000 ?a) 'emacsvox-agent-shell-diff-heading 'label)
            "  end  ")
    (let* ((body (cons (point-min) (point-max)))
           (full (let ((emacsvox-agent-shell-block-navigation-max-characters nil))
                   (emacsvox-agent-shell--block-navigation-body-text body))))
      (dolist (limit '(16 4097 6200 12000))
        (let* ((emacsvox-agent-shell-block-navigation-max-characters limit)
               (preview (emacsvox-agent-shell--block-navigation-body-text body)))
          (should (equal-including-properties preview
                                              (emacsvox-agent-shell--block-navigation-body-text full)))
          (should (equal (get-text-property 0 'emacsvox-aural-facts preview) '(:role heading)))))
      (should (string-match-p "next File: a+" full))
      (should-not (string-match-p "hidden" full)))))

(ert-deftest emacsvox-agent-shell-block-body-limit-can-be-disabled ()
  "A nil navigation limit should retain the complete normalized body."
  (let ((emacsvox-agent-shell-block-navigation-max-characters nil))
    (should
     (equal
      (emacsvox-agent-shell--block-navigation-body-text
       " first line\nsecond line ")
      "first line second line"))))

(ert-deftest emacsvox-agent-shell-expansion-speech-excludes-body ()
  "Expansion feedback should report state without copying body content."
  (should
   (equal
    (emacsvox-agent-shell--expanded-block-speech
     (list :type 'thought :label "Thinking"
           :body (make-string 50000 ?x)))
    "Thinking, expanded.")))

(ert-deftest emacsvox-agent-shell-foldable-locations-expose-visibility ()
  "Foldable transcript locations should expose canonical visibility facts."
  (emacsvox-agent-shell-test--with-semantic-blocks
    (let* ((locations (emacsvox-agent-shell--block-locations))
           (activity
            (seq-find
             (lambda (location)
               (eq (plist-get location :type) 'activity-group))
             locations))
           (plan
            (seq-find
             (lambda (location)
               (eq (plist-get location :type) 'plan))
             locations))
           (activity-facts
            (emacsvox-agent-shell--block-location-facts
             activity 'focus-entered))
           (plan-facts
            (emacsvox-agent-shell--block-location-facts
             plan 'focus-entered)))
      (should (eq (plist-get activity :visibility) 'folded))
      (should (eq (plist-get plan :visibility) 'expanded))
      (should (eq (plist-get activity-facts :visibility) 'folded))
      (should (eq (plist-get plan-facts :visibility) 'expanded)))))

(ert-deftest emacsvox-agent-shell-feature-fragments-are-optional-built-ins ()
  "Agent Shell feature fragments are read-only and remain opt-in."
  (dolist
      (fragment
       '(agent-shell-block-type-labels
         agent-shell-block-type-cues
         agent-shell-block-visibility-cues
         agent-shell-block-visibility-labels))
    (let ((entry (emacsvox-aural-feature-fragment-entry fragment)))
      (should entry)
      (should (emacsvox-aural-feature-fragment-entry-built-in entry))
      (should
       (eq
        (emacsvox-aural-feature-fragment-entry-collection entry)
        'agent-shell))
      (should
       (equal
        (emacsvox-aural-feature-fragment-entry-source entry)
        "emacsvox-aural-provider-workflows"))
      (should-not
       (emacsvox-aural-feature-fragment-enabled-p fragment)))))

(ert-deftest emacsvox-agent-shell-feature-fragments-compose-on-navigation ()
  "Agent Shell labels, cues, and trailing visibility compose in order."
  (let ((emacsvox-aural-active-scheme 'default)
        (emacsvox-aural-enabled-feature-fragments
         '(agent-shell-block-type-labels
           agent-shell-block-type-cues
           agent-shell-block-visibility-cues
           agent-shell-block-visibility-labels))
        (emacsvox-aural-user-rules nil)
        (emacsvox-aural-session-rules nil)
        (emacsvox-aural-buffer-rules nil)
        (facts
         '(:role agent-thought :events (focus-entered)
           :agent-block-kind thought :visibility folded))
        (context
         '(:module agent-shell :mode agent-shell-mode
           :occasion navigation)))
    (let* ((plan (emacsvox-aural-resolve-active facts context))
           (concrete (emacsvox-aural-compile-plan plan facts context)))
      (should
       (equal
        (mapcar
         #'emacsvox-aural-concrete-action-id
         (emacsvox-aural-concrete-plan-before concrete))
        '(agent-shell-block-type-label-action
          agent-shell-thought-cue-action
          agent-shell-navigated-folded-cue-action)))
      (should
       (equal
        (emacsvox-aural-concrete-action-text
         (car (emacsvox-aural-concrete-plan-before concrete)))
        "thought"))
      (should
       (equal
        (mapcar
         #'emacsvox-aural-concrete-action-cue
         (cdr (emacsvox-aural-concrete-plan-before concrete)))
        '(progress close-object)))
      (should
       (equal
        (mapcar
         #'emacsvox-aural-concrete-action-text
         (emacsvox-aural-concrete-plan-after concrete))
        '("collapsed"))))))

(ert-deftest emacsvox-agent-shell-visibility-labels-follow-navigation-content ()
  "The optional visibility words should follow only navigated block content."
  (let ((emacsvox-aural-active-scheme 'default)
        (emacsvox-aural-enabled-feature-fragments
         '(agent-shell-block-visibility-labels))
        (emacsvox-aural-user-rules nil)
        (emacsvox-aural-session-rules nil)
        (emacsvox-aural-buffer-rules nil)
        (context
         '(:module agent-shell :mode agent-shell-mode
           :occasion navigation)))
    (dolist (case '((folded "collapsed") (expanded "expanded")))
      (let* ((visibility (car case))
             (expected (cadr case))
             (facts
              (list :role 'agent-block :events '(focus-entered)
                    :agent-block-kind 'thought :visibility visibility))
             (plan (emacsvox-aural-resolve-active facts context))
             (concrete
              (emacsvox-aural-compile-plan plan facts context)))
        (should
         (equal
          (mapcar
           #'emacsvox-aural-concrete-action-text
           (emacsvox-aural-concrete-plan-after concrete))
          (list expected)))))
    (let* ((state-context
            '(:module agent-shell :mode agent-shell-mode
              :occasion state-change))
           (state-facts
            '(:role agent-block :events (visibility-changed)
              :agent-block-kind thought :visibility folded))
           (plan
            (emacsvox-aural-resolve-active state-facts state-context))
           (concrete
            (emacsvox-aural-compile-plan
             plan state-facts state-context)))
      (should-not (emacsvox-aural-concrete-plan-after concrete)))))

(ert-deftest emacsvox-agent-shell-visibility-fragment-replaces-toggle-cue ()
  "The visibility fragment should replace, not duplicate, the fallback cue."
  (let ((emacsvox-aural-active-scheme 'default)
        (emacsvox-aural-enabled-feature-fragments
         '(agent-shell-block-visibility-cues))
        (emacsvox-aural-user-rules nil)
        (emacsvox-aural-session-rules nil)
        (emacsvox-aural-buffer-rules nil)
        (facts
         '(:role agent-block :events (visibility-changed)
           :agent-block-kind activity-group :visibility expanded))
        (context
         '(:module agent-shell :mode agent-shell-mode
           :occasion state-change)))
    (let ((plan
           (emacsvox-aural-resolve-legacy-icon
            'open-object context facts)))
      (should
       (equal
        (mapcar
         #'emacsvox-aural-action-id
         (emacsvox-aural-render-plan-before plan))
        '(agent-shell-toggled-expanded-cue-action)))
      (should
       (eq
        (emacsvox-aural-action-cue
         (car (emacsvox-aural-render-plan-before plan)))
        'open-object)))))

(ert-deftest emacsvox-agent-shell-recursive-fold-announces-actual-target ()
  "Recursive folding emits one cue for the group, even from a folded child."
  (skip-unless (memq '&optional (help-function-arglist #'agent-shell-ui-toggle-fragment t)))
  (dolist (target '(group folded-child expanded-child ungrouped))
    (ert-info ((format "Recursive toggle from %s" target))
      (emacsvox-agent-shell-test--with-semantic-blocks
        (let ((group (seq-find (lambda (x) (eq (plist-get x :type) 'activity-group))
                              (emacsvox-agent-shell--block-locations))))
          (goto-char (plist-get group :position))
          (agent-shell-ui--toggle-fragment-at-point)
          (when (memq target '(folded-child expanded-child ungrouped))
            (let ((child (seq-find (lambda (x)
                                    (eq (plist-get x :type)
                                        (if (eq target 'ungrouped) 'plan 'thought)))
                                  (emacsvox-agent-shell--block-locations))))
              (goto-char (plist-get child :position))
              (when (eq target 'expanded-child)
                (agent-shell-ui--toggle-fragment-at-point))))
          (dolist (visibility '(folded expanded))
            (let* ((current-prefix-arg '(4))
                   (presentations (emacsvox-agent-shell-test--capture-presentations
                                    (call-interactively #'agent-shell-ui-toggle-fragment)))
                   (facts (nth 2 (car presentations))))
              (should (= 1 (length presentations)))
              (should (eq (plist-get facts :agent-block-kind)
                          (if (eq target 'ungrouped) 'plan 'activity-group)))
              (should (eq (plist-get facts :visibility) visibility))
              (if (eq visibility 'folded)
                  (should (eq (caar presentations) 'submit-actions))
                (should (string-suffix-p ", expanded." (nth 1 (car presentations)))))
            (unless (eq target 'ungrouped)
              (dolist (child (agent-shell-ui--group-children
                             :group-qualified-id (map-elt (plist-get group :state) :qualified-id)))
                (should (eq (not (null (map-elt (get-text-property (map-elt child :start)
                                                                 'agent-shell-ui-state) :collapsed)))
                            (eq visibility 'folded))))))))))))

(ert-deftest emacsvox-agent-shell-fold-toggle-emits-state-change-facts ()
  "An interactive fragment toggle should announce its new visibility."
  (emacsvox-agent-shell-test--with-semantic-blocks
    (let* ((activity
            (seq-find
             (lambda (location)
               (eq (plist-get location :type) 'activity-group))
             (emacsvox-agent-shell--block-locations))))
      (goto-char (plist-get activity :position))
      (let* ((presentations
              (emacsvox-agent-shell-test--capture-presentations
                (call-interactively
                 #'agent-shell-ui-toggle-fragment))))
        (should (= (length presentations) 1))
        (dolist (presentation presentations)
          (let ((facts (nth 2 presentation)))
            (should (eq (plist-get facts :role) 'agent-block))
            (should
             (equal (plist-get facts :events) '(visibility-changed)))
            (should
             (eq (plist-get facts :agent-block-kind) 'activity-group))
            (should (eq (plist-get facts :visibility) 'expanded))
            (should (eq (nth 3 presentation) 'agent-shell))
            (should (eq (nth 4 presentation) 'state-change))))
        (should
         (eq (caar presentations) 'submit))
        (should
         (equal
          (cadar presentations)
          "Activity group, Thought, read a file, expanded."))
        (should
         (eq
          (plist-get
           (emacsvox-agent-shell--fragment-location-at-position
            (point))
           :visibility)
          'expanded))))))

(ert-deftest emacsvox-agent-shell-fold-action-ret-announces-state-concisely ()
  "Inline RET should announce visibility without reading complete bodies."
  (emacsvox-agent-shell-test--with-semantic-blocks
    (let* ((activity
            (seq-find
             (lambda (location)
               (eq (plist-get location :type) 'activity-group))
             (emacsvox-agent-shell--block-locations))))
      (goto-char (plist-get activity :position))
      (let ((action (key-binding (kbd "RET"))))
        (should (functionp action))
        (should (eq action 'agent-shell-ui-toggle-fragment))
        (should
         (equal
          (emacsvox-agent-shell-test--capture-events
            (call-interactively action)
            (call-interactively (key-binding (kbd "RET"))))
          '((icon open-object)
            (speak
             "Activity group, Thought, read a file, expanded.")
            (icon close-object)))))
      (should
       (eq
        (plist-get
         (emacsvox-agent-shell--fragment-location-at-position (point))
         :visibility)
        'folded)))))

(ert-deftest emacsvox-agent-shell-thought-toggle-announces-state-concisely ()
  "A Thought toggle should announce expansion and stay silent on collapse."
  (emacsvox-agent-shell-test--with-semantic-blocks
    (let ((activity
           (seq-find
            (lambda (location)
              (eq (plist-get location :type) 'activity-group))
            (emacsvox-agent-shell--block-locations))))
      (goto-char (plist-get activity :position))
      (agent-shell-ui--toggle-fragment-at-point))
    (let ((thought
           (seq-find
            (lambda (location)
              (eq (plist-get location :type) 'thought))
            (emacsvox-agent-shell--block-locations))))
      (should (eq (plist-get thought :visibility) 'folded))
      (goto-char (plist-get thought :position))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (call-interactively #'agent-shell-ui-toggle-fragment)
          (call-interactively #'agent-shell-ui-toggle-fragment))
        '((icon open-object)
          (speak "Thinking, expanded.")
          (icon close-object)))))))

(ert-deftest emacsvox-agent-shell-decorated-thought-toggle-is-semantic ()
  "A rendered thought icon should not enter expansion speech."
  (with-temp-buffer
    (agent-shell-ui-update-fragment
     (agent-shell-ui-make-fragment-model
      :namespace-id "1" :block-id "1-agent_thought_chunk"
      :label-left
      (concat
       "✶ "
       (propertize
        "Thinking" 'font-lock-face 'agent-shell-section-heading))
      :body "Reasoning")
     :expanded nil)
    (setq major-mode 'agent-shell-mode)
    (goto-char (point-min))
    (search-forward "Thinking")
    (goto-char (match-beginning 0))
    (let ((location
           (emacsvox-agent-shell--fragment-location-at-position (point))))
      (should (equal (plist-get location :label) "Thinking"))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (call-interactively #'agent-shell-ui-toggle-fragment))
        '((icon open-object)
          (speak "Thinking, expanded.")))))))

(ert-deftest emacsvox-agent-shell-internal-fold-toggle-remains-silent ()
  "Programmatic use of the internal fold primitive should remain silent."
  (emacsvox-agent-shell-test--with-semantic-blocks
    (let* ((activity
            (seq-find
             (lambda (location)
               (eq (plist-get location :type) 'activity-group))
             (emacsvox-agent-shell--block-locations))))
      (goto-char (plist-get activity :position))
      (should-not
       (emacsvox-agent-shell-test--capture-events
         (agent-shell-ui--toggle-fragment-at-point)))
      (should
       (eq
        (plist-get
         (emacsvox-agent-shell--fragment-location-at-position (point))
         :visibility)
        'expanded)))))

(ert-deftest emacsvox-agent-shell-toggle-all-emits-one-aggregate-change ()
  "Toggling all fragments should announce one aggregate visibility result."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (let* ((ems--interactive-fn-name
            'agent-shell-ui-toggle-all-fragments)
           (presentations
           (emacsvox-agent-shell-test--capture-presentations
              (emacsvox-agent-shell--toggle-all-fragments-around
               (lambda ()
                 (setq agent-shell-ui--fold-toggle-state 'collapsed)
                 'toggled)))))
      (should (= (length presentations) 1))
      (dolist (presentation presentations)
        (let ((facts (nth 2 presentation)))
          (should (eq (plist-get facts :role) 'agent-session))
          (should (equal (plist-get facts :events) '(visibility-changed)))
          (should (eq (plist-get facts :visibility) 'folded))
          (should (eq (nth 4 presentation) 'state-change))))
      (should
       (equal
        (mapcar (lambda (presentation) (car presentation))
                presentations)
        '(submit)))
      (should
       (equal (cadar presentations)
              "All Agent Shell blocks collapsed")))))

(ert-deftest emacsvox-agent-shell-block-navigation-expands-activity-members ()
  "Selecting a hidden thought or tool should expand its activity group."
  (dolist (case '((thought "Thinking, collapsed.")
                  (tool-call
                   "completed Read file, collapsed.")))
    (emacsvox-agent-shell-test--with-semantic-blocks
      (let* ((type (car case))
             (location
              (seq-find
               (lambda (candidate)
                 (eq (plist-get candidate :type) type))
               (emacsvox-agent-shell--block-locations))))
        (should (invisible-p (plist-get location :position)))
        (goto-char (point-min))
        (should
         (equal
          (emacsvox-agent-shell-test--capture-events
            (emacsvox-agent-shell--jump-block-of-type type 'forward))
          `((stop nil)
            (icon large-movement)
            (speak ,(cadr case)))))
        (should (= (point) (plist-get location :position)))
        (should-not (invisible-p (point)))))))

(ert-deftest emacsvox-agent-shell-block-navigation-reads-activity-group ()
  "Manual navigation should identify a descriptive activity-group header."
  (emacsvox-agent-shell-test--with-semantic-blocks
    (goto-char (point-min))
    (should
     (equal
      (emacsvox-agent-shell-test--capture-events
        (emacsvox-agent-shell--jump-block-of-type
         'user-prompt 'forward))
      '((stop nil)
        (icon large-movement)
        (speak "Codex> first request continued request"))))
    (goto-char (point-min))
    (should
     (equal
      (emacsvox-agent-shell-test--capture-events
        (emacsvox-agent-shell--jump-block-of-type
         'activity-group 'forward))
      '((stop nil)
        (icon large-movement)
        (speak
         "Activity group, Thought, read a file, collapsed."))))))

(ert-deftest emacsvox-agent-shell-legacy-tool-group-remains-navigable ()
  "Old tool-call group IDs and the former type name should remain usable."
  (with-temp-buffer
    (insert "before\n")
    (agent-shell-ui-update-fragment
     (agent-shell-ui-make-fragment-model
      :namespace-id "1" :block-id "tool-123"
      :label-left "completed" :label-right "Read file"
      :group-id "tool-calls-1" :group-label "Tool calls"
      :group-expanded nil)
     :expanded nil)
    (setq major-mode 'agent-shell-mode)
    (let ((group
           (seq-find
            (lambda (location)
              (eq (plist-get location :type) 'activity-group))
            (emacsvox-agent-shell--block-locations))))
      (should group)
      (should
       (equal (map-elt (plist-get group :state) :qualified-id)
              "1-tool-calls-1"))
      (goto-char (point-min))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (emacsvox-agent-shell--jump-block-of-type
           'tool-group 'forward))
        '((stop nil)
          (icon large-movement)
          (speak "Activity group, Tool calls, collapsed.")))))))

(ert-deftest emacsvox-agent-shell-block-navigation-does-not-wrap ()
  "Typed navigation should read bodies and stop at transcript boundaries."
  (emacsvox-agent-shell-test--with-semantic-blocks
    (goto-char (point-min))
    (should
     (equal
      (emacsvox-agent-shell-test--capture-events
        (emacsvox-agent-shell--jump-block-of-type
         'agent-response 'forward)
        (emacsvox-agent-shell--jump-block-of-type
         'agent-response 'forward))
      '((stop nil)
        (icon large-movement)
        (speak "First answer with a second line")
        (stop nil)
        (icon large-movement)
        (speak "Second answer"))))
    (should
     (equal
      (emacsvox-agent-shell-test--capture-events
        (emacsvox-agent-shell--jump-block-of-type
         'agent-response 'forward))
      '((icon warn-user)
        (speak "No later agent response block."))))
    (should (= (point) (point-max)))
    (should
     (equal
      (emacsvox-agent-shell-test--capture-events
        (emacsvox-agent-shell--jump-block-of-type
         'agent-response 'backward))
      '((stop nil)
        (icon large-movement)
        (speak "Second answer"))))))

(ert-deftest emacsvox-agent-shell-block-navigation-is-directional ()
  "Navigation should not rebuild all semantic locations for each move."
  (emacsvox-agent-shell-test--with-semantic-blocks
    (goto-char (point-min))
    (should
     (equal
      (emacsvox-agent-shell-test--capture-events
        (cl-letf
            (((symbol-function 'emacsvox-agent-shell--block-locations)
              (lambda ()
                (ert-fail "Navigation enumerated the whole transcript")))
             ((symbol-function 'emacsvox-agent-shell--fragment-locations)
              (lambda ()
                (ert-fail "Navigation enumerated every fragment"))))
          (emacsvox-agent-shell--jump-block-of-type
           'agent-response 'forward)
          (emacsvox-agent-shell--jump-block-of-type
           'agent-response 'forward)))
      '((stop nil)
        (icon large-movement)
        (speak "First answer with a second line")
        (stop nil)
        (icon large-movement)
        (speak "Second answer"))))
    (goto-char (point-min))
    (search-forward "second line")
    (backward-char 3)
    (cl-letf
        (((symbol-function 'emacsvox-agent-shell--block-locations)
          (lambda ()
            (ert-fail "Context lookup enumerated the whole transcript"))))
      (should
       (eq
        (plist-get (emacsvox-agent-shell--block-location-at-point) :type)
        'agent-response)))))

(ert-deftest emacsvox-agent-shell-local-block-lookup-skips-prompt-scan ()
  "Fragment metadata should prevent a transcript-wide legacy prompt scan."
  (with-temp-buffer
    (insert
     (propertize
      "Current response"
      'agent-shell-ui-state
      '((:qualified-id . "1-agent_message_chunk"))
      'agent-shell-ui-section 'body))
    (setq major-mode 'agent-shell-mode)
    (goto-char (point-min))
    (cl-letf
        (((symbol-function
           'emacsvox-agent-shell--prompt-location-at-position)
          (lambda (&rest _)
            (ert-fail "Local lookup searched legacy prompt properties"))))
      (should
       (eq
        (plist-get
         (emacsvox-agent-shell--block-location-at-point)
         :type)
        'agent-response)))))

(ert-deftest emacsvox-agent-shell-live-prompt-lookup-uses-local-fields ()
  "Live Comint prompts and multiline input should not scan the transcript."
  (with-temp-buffer
    (insert
     (propertize
      (concat (make-string 100000 ?x) "\n")
      'field 'output
      'rear-nonsticky '(field)))
    (let ((prompt-start (point)))
      (insert
       (propertize
        "Codex> "
        'font-lock-face
        '(comint-highlight-prompt comint-highlight-prompt)
        'face '(comint-highlight-prompt comint-highlight-prompt)
        'field 'output
        'rear-nonsticky '(field font-lock-face face)))
      (let ((input-start (point)))
        (insert
         (propertize
          "first line\n\nsecond line"
          'font-lock-face 'comint-highlight-input
          'face 'comint-highlight-input))
        (let ((marker-start (point))
              positions)
          (insert
           (propertize
            "<shell-maker-end-of-prompt>"
            'shell-maker--marker t
            'field 'output
            'invisible t))
          (setq major-mode 'agent-shell-mode)
          (setq positions
                (list
                 prompt-start
                 input-start
                 (save-excursion
                   (goto-char input-start)
                   (forward-line 2)
                   (point))
                 (1- marker-start)))
          (should-not (get-text-property input-start 'field))
          (cl-letf
              (((symbol-function
                 'emacsvox-agent-shell--prompt-location-at-position)
                (lambda (&rest _)
                  (ert-fail "Local prompt lookup scanned the transcript"))))
            (dolist (position positions)
              (let ((location
                     (emacsvox-agent-shell--block-location-at-point
                      position)))
                (should (eq (plist-get location :type) 'user-prompt))
                (should (= (plist-get location :position) prompt-start))
                (should (= (plist-get location :end) marker-start))))))))))

(ert-deftest emacsvox-agent-shell-output-blank-skips-prompt-scan ()
  "An unclassified Shell Maker output blank should be locally conclusive."
  (with-temp-buffer
    (insert
     (propertize
      (concat (make-string 100000 ?x) "\n\n")
      'field 'output))
    (setq major-mode 'agent-shell-mode)
    (goto-char (point-min))
    (forward-line 1)
    (should (= (line-beginning-position) (line-end-position)))
    (cl-letf
        (((symbol-function
           'emacsvox-agent-shell--prompt-location-at-position)
          (lambda (&rest _)
            (ert-fail "Output blank searched legacy prompt properties"))))
      (should-not (emacsvox-agent-shell--block-location-at-point))
      (should-not
       (emacsvox-agent-shell--block-location-at-point (point-max))))))

(ert-deftest emacsvox-agent-shell-unclassified-input-keeps-prompt-fallback ()
  "Plain nil-field text should retain legacy prompt containment lookup."
  (with-temp-buffer
    (insert "legacy input")
    (setq major-mode 'agent-shell-mode)
    (let (called)
      (cl-letf
          (((symbol-function
             'emacsvox-agent-shell--prompt-location-at-position)
            (lambda (&rest _)
              (setq called t)
              nil)))
        (should-not (emacsvox-agent-shell--block-location-at-point)))
      (should called))))

(ert-deftest emacsvox-agent-shell-prompt-search-recognizes-comint-face ()
  "Legacy directional lookup should recognize Shell Maker's live face."
  (with-temp-buffer
    (let ((prompt-start (point)))
      (insert
       (propertize
        "Codex> "
        'font-lock-face
        '(comint-highlight-prompt comint-highlight-prompt)))
      (insert "request")
      (let ((marker-start (point)))
        (insert
         (propertize
          "<shell-maker-end-of-prompt>"
          'shell-maker--marker t
          'invisible t))
        (setq major-mode 'agent-shell-mode)
        (let ((location
               (emacsvox-agent-shell--prompt-location-at-position
                prompt-start)))
          (should (eq (plist-get location :type) 'user-prompt))
          (should (= (plist-get location :position) prompt-start))
          (should (= (plist-get location :end) marker-start)))))))

(ert-deftest emacsvox-agent-shell-block-navigation-keeps-adjacent-fragments ()
  "Directional search should not skip adjacent matching property runs."
  (with-temp-buffer
    (let ((first-start (point)))
      (insert "first")
      (add-text-properties
       first-start (point)
       '(agent-shell-ui-state
         ((:qualified-id . "1-agent_message_chunk"))
         agent-shell-ui-section body)))
    (let ((second-start (point)))
      (insert "second")
      (add-text-properties
       second-start (point)
       '(agent-shell-ui-state
         ((:qualified-id . "2-agent_message_chunk"))
         agent-shell-ui-section body))
      (setq major-mode 'agent-shell-mode)
      (goto-char (point-min))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (emacsvox-agent-shell--jump-block-of-type
           'agent-response 'forward))
        '((stop nil)
          (icon large-movement)
          (speak "second"))))
      (should (= (point) second-start)))))

;;; Comments on source lines

(defvar agent-shell-annotation-mode)
(defvar agent-shell-annotation--items)

(defun emacsvox-agent-shell-test--annotate (comment)
  "Attach COMMENT through the installed Agent Shell command without prompting."
  (cl-letf (((symbol-function 'read-string) (lambda (&rest _) comment)))
    (emacsvox-agent-shell-test--capture-events
      (call-interactively #'agent-shell-annotate))))

(defun emacsvox-agent-shell-test--annotated-lines (test)
  "Run TEST in a buffer whose second and third lines share a comment.
With an older pin supply only the range and stale queries needed by line
reading.  Exercise the installed commands whenever they are available."
  (require 'emacsvox-advice)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (emacs-lisp-mode)
      (insert ";; A substantially longer opening line\n(foo)\n(bar)\n;; Another long line\n")
      (goto-char (point-min))
      (forward-line 1)
      (let ((beg (point)) (end (line-end-position 2)))
        (if (featurep 'agent-shell-annotation)
            (unwind-protect
                (progn
                  (push-mark end t t)
                  (let ((transient-mark-mode t))
                    (emacsvox-agent-shell-test--annotate "Check both calls"))
                  (funcall test (map-elt (car agent-shell-annotation--items) :overlay)))
              (agent-shell-annotation-mode -1))
          (let* ((overlay (make-overlay beg end))
                 (agent-shell-annotation-mode t)
                 (agent-shell-annotation--items (list (list (cons :overlay overlay))))
                 (advice #'emacsvox-agent-shell--annotation-motion))
            (overlay-put overlay 'after-string "\n\nMe  Check both calls\n\n")
            (cl-letf (((symbol-function 'agent-shell-annotation--item-at-point)
                       (lambda () (and (<= beg (point) end) (car agent-shell-annotation--items))))
                      ((symbol-function 'agent-shell-annotation--stale-p) #'ignore))
              (unwind-protect
                  (progn
                    (dolist (command '(next-line previous-line))
                      (advice-add command :around advice '((depth . -20))))
                    (funcall test overlay))
                (dolist (command '(next-line previous-line))
                  (advice-remove command advice))))))))))

(ert-deftest emacsvox-agent-shell-annotation-entry-is-one-transaction ()
  "Both directions cue entry once.  Keep the source voice and restore cards."
  (emacsvox-agent-shell-test--annotated-lines
   (lambda (overlay)
     (let ((card (overlay-get overlay 'after-string))
           (line-move-visual nil))
       (goto-char (point-min))
       (dolist (step '((next-line "Annotation. (foo)" t)
                       (next-line "(bar)" nil)
                       (next-line ";; Another long line" nil)
                       (previous-line "Annotation. (bar)" t)
                       (previous-line "(foo)" nil)))
         (let* ((events (emacsvox-agent-shell-test--capture-events
                          (funcall-interactively (car step) 1 t)))
                (text (cadr (assq 'speak events))))
           (should (equal (seq-filter (lambda (e) (eq 'speak (car e))) events)
                          (list (list 'speak (nth 1 step)))))
           (should (eq (and (nth 2 step) 'voice-annotate)
                       (get-text-property 0 'personality text)))
           (should-not (eq 'voice-annotate (get-text-property (1- (length text)) 'personality text)))
           (should (equal (and (nth 2 step) '((icon mark-object)))
                          (seq-filter (lambda (e) (eq (car e) 'icon)) events)))
           (should (equal-including-properties card (overlay-get overlay 'after-string)))))
       (goto-char (point-min))
       (should-error (funcall-interactively #'previous-line 1) :type 'beginning-of-buffer)
       (should (equal-including-properties card (overlay-get overlay 'after-string)))))))

(ert-deftest emacsvox-agent-shell-annotation-graphical-motion ()
  "Visual arrows cross the card with no silent stop, even at the last column."
  (skip-unless (display-graphic-p))
  (emacsvox-agent-shell-test--annotated-lines
   (lambda (overlay)
     (let ((line-move-visual t) (card (overlay-get overlay 'after-string)))
       (goto-char (point-min))
       (move-to-column 16)
       (dolist (step '(("<down>" 2 "Annotation. (foo)") ("<down>" 3 "(bar)")
                       ("<down>" 4 ";; Another long line") ("<up>" 3 "Annotation. (bar)")
                       ("<up>" 2 "(foo)") ("<up>" 1 ";; A substantially longer opening line")))
         (redisplay t)
         (let ((events (emacsvox-agent-shell-test--capture-events
                         (execute-kbd-macro (kbd (car step))))))
           (should (= (line-number-at-pos) (nth 1 step)))
           (should (equal (mapcar #'cadr (seq-filter (lambda (e) (eq 'speak (car e))) events))
                          (list (nth 2 step))))
           ;; Agent Shell changes the card's face as point enters and leaves.
           (should (equal card (overlay-get overlay 'after-string)))
           (when (featurep 'agent-shell-annotation)
             (should (eq (overlay-get overlay 'face)
                         (and (memq (line-number-at-pos) '(2 3))
                              'agent-shell-annotation-selected-text))))))))))

(ert-deftest emacsvox-agent-shell-annotation-brackets-respect-source-keys ()
  "Use only free keys and leave editable text and existing prefixes alone."
  (dolist (mode '(emacs-lisp-mode diff-mode org-mode))
    (with-temp-buffer
      (funcall mode)
      (let* ((emacsvox-agent-shell--annotations-active t)
             (agent-shell-annotation-mode t)
             (keys '("[" "]" "C-c [" "C-c ]"))
             (bindings (lambda () (mapcar (lambda (k) (key-binding (kbd k))) keys)))
             (before (funcall bindings)))
        (emacsvox-agent-shell--annotation-keys)
        (should (equal (funcall bindings)
                       (append (seq-take before 2)
                               (if (eq mode 'org-mode) (nthcdr 2 before)
                                 '(agent-shell-annotation-previous agent-shell-annotation-next)))))
        (setq agent-shell-annotation-mode nil)
        (emacsvox-agent-shell--annotation-keys)
        (should (equal before (funcall bindings))))))
  (with-temp-buffer
    (use-local-map (make-sparse-keymap))
    (local-set-key (kbd "C-c") #'ignore)
    (let ((emacsvox-agent-shell--annotations-active t)
          (agent-shell-annotation-mode t))
      (emacsvox-agent-shell--annotation-keys)
      (should (eq 'ignore (key-binding (kbd "C-c")))))))

(ert-deftest emacsvox-agent-shell-annotation-selector-keeps-transcript-repeat ()
  "Offer the review list only with annotation support and keep the last block type."
  (let ((emacsvox-agent-shell--block-navigation-type 'heading)
        direction)
    (should (eq (featurep 'agent-shell-annotation) emacsvox-agent-shell--annotations-active))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_ candidates &rest _args)
                 (if emacsvox-agent-shell--annotations-active
                     (progn (should (member "Annotations" candidates)) "Annotations")
                   (should-not (member "Annotations" candidates))
                   "Heading")))
              ((symbol-function 'emacsvox-agent-shell-list-annotations)
               (lambda (&optional backward) (setq direction (if backward 'back 'forward)))))
      (let ((emacsvox-agent-shell--annotations-active nil))
        (should (eq (emacsvox-agent-shell--read-block-type) 'heading)))
      (let ((emacsvox-agent-shell--annotations-active t))
        (emacsvox-agent-shell-next-block-of-type)
        (should (eq direction 'forward))
        (emacsvox-agent-shell-previous-block-of-type)
        (should (eq direction 'back))
        (should (eq emacsvox-agent-shell--block-navigation-type 'heading))))))

;; These commands first appeared after the integration pin.  Exercise their
;; real overlays, prompt handling and keymaps when testing a current install.
(when (featurep 'agent-shell-annotation)
  (ert-deftest emacsvox-agent-shell-annotation-edit-inspect-and-repeat ()
    "Editing leaves the buffer intact.  Jump, repeat and inspect from end of line."
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (emacs-lisp-mode)
        (let ((original "start\nfirst\nbetween\nsecond\nend\n")
              (read (lambda (key)
                      (cadr (assq 'speak (emacsvox-agent-shell-test--capture-events
                                           (execute-kbd-macro (kbd key))))))))
          (insert original)
          (goto-char (point-min))
          (unwind-protect
              (progn
                (forward-line)
                (should (equal (cadr (assq 'speak (emacsvox-agent-shell-test--annotate "First")))
                               "Annotation added."))
                (should (equal (cadr (assq 'speak (emacsvox-agent-shell-test--annotate "Edited")))
                               "Annotation updated."))
                (should (equal (cadr (assq 'speak (emacsvox-agent-shell-test--annotate "Edited")))
                               "Annotation unchanged."))
                (forward-line 2)
                (emacsvox-agent-shell-test--annotate "Second")
                (goto-char (point-min))
                (should (equal (funcall read "C-c ]") "Annotation 1 of 2. Line 2. Edited"))
                (with-temp-buffer
                  (should (eq (key-binding (kbd "]")) 'self-insert-command)))
                (should (equal (funcall read "]") "Annotation 2 of 2. Line 4. Second"))
                (should (equal (funcall read "[") "Annotation 1 of 2. Line 2. Edited"))
                (should-error (funcall read "[") :type 'user-error)
                (should (eq (key-binding (kbd "[")) 'self-insert-command))
                (end-of-line)
                (let ((speech (funcall read "C-e M-l")))
                  (should (equal speech "Annotation. Line 2. Edited"))
                  (should (eq (get-text-property 0 'personality speech) 'voice-annotate)))
                (should (equal (buffer-string) original))
                (should (eq (key-binding (kbd "[")) 'self-insert-command))
                (insert " updated")
                (should (equal (funcall read "C-e M-l") "Stale annotation. Line 2. Edited"))
                (cl-letf (((symbol-function 'y-or-n-p) #'ignore))
                  (should-not (assq 'speak (emacsvox-agent-shell-test--capture-events
                                             (call-interactively #'agent-shell-annotation-delete)))))
                (cl-letf (((symbol-function 'y-or-n-p) #'always))
                  (should (assq 'speak (emacsvox-agent-shell-test--capture-events
                                         (call-interactively #'agent-shell-annotation-delete))))
                  (should (assq 'speak (emacsvox-agent-shell-test--capture-events
                                         (call-interactively #'agent-shell-annotation-clear-all)))))
                (should-not (key-binding (kbd "C-c ]")))
                (should-not (key-binding (kbd "C-c ["))))
            (agent-shell-annotation-mode -1))))))

  (ert-deftest emacsvox-agent-shell-annotation-reading-keeps-speech-marks ()
    "Keep marked words out of history when reading or replaying a comment."
    (require 'emacsvox-test-speech)
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (insert "Sample source")
        (let ((source (current-buffer))
              (voice-lock-mode t)
              (agent-shell-cwd-function (lambda () default-directory))
              review)
          (unwind-protect
              (progn
                (emacsvox-agent-shell-test--annotate
                 (emacsvox-agent-shell-test--marked-event-text))
                (emacsvox-agent-shell-test--check-response-marks
                 #'emacsvox-speak-overlay-properties)
                (emacsvox-agent-shell-test--capture-events
                  (emacsvox-agent-shell-list-annotations))
                (setq review (current-buffer))
                (should (derived-mode-p 'emacsvox-agent-shell-annotation-list-mode))
                (should-not (string-match-p "Mask\\|Fern" (buffer-string)))
                (emacsvox-agent-shell-test--check-response-marks
                 #'emacsvox-agent-shell--annotation-read-row))
            (when (and (buffer-live-p review) (not (eq source review)))
              (kill-buffer review))
            (with-current-buffer source (agent-shell-annotation-mode -1)))))))

  (ert-deftest emacsvox-agent-shell-annotation-review-scopes-and-rechecks-items ()
    "Review the project, retain detached notes and follow a relocated source."
    (save-window-excursion
      (let* ((root (file-name-as-directory (make-temp-name
                                            (expand-file-name "source" temporary-file-directory))))
             (agent-shell-cwd-function (lambda () root))
             (source (generate-new-buffer " *annotated source*"))
             (other (generate-new-buffer " *other source*"))
             review)
        (unwind-protect
            (progn
              (dolist (buffer (list source other))
                (with-current-buffer buffer
                  (setq default-directory
                        (if (eq source buffer) (concat root "sub/")
                          (concat (directory-file-name root) "-elsewhere/")))
                  (insert "one\ntwo\nthree\n")
                  (goto-char (point-min))
                  (emacsvox-agent-shell-test--annotate
                   (if (eq buffer source) "Inspect this" "Outside project"))))
              (with-current-buffer source
                (forward-line)
                (emacsvox-agent-shell-test--annotate "Lost text")
                (delete-region (line-beginning-position) (line-beginning-position 2)))
              (emacsvox-agent-shell-test--capture-events
                (emacsvox-agent-shell-list-annotations t))
              (setq review (current-buffer))
              (should (derived-mode-p 'emacsvox-agent-shell-annotation-list-mode))
              (should (equal 2 (line-number-at-pos)))
              (should (string-match-p "Stale annotation.*Lost text" (buffer-string)))
              (should-not (string-match-p "Outside project" (buffer-string)))
              (let* ((events (emacsvox-agent-shell-test--capture-events
                               (execute-kbd-macro (kbd "SPC"))))
                     (text (cadr (assq 'speak events))))
                (should (string-match-p "2 of 2. Stale annotation.*Lost text" text))
                (should (eq (get-text-property 0 'personality text) 'voice-annotate)))
              (should-error (call-interactively (key-binding (kbd "RET"))) :type 'user-error)
              (emacsvox-agent-shell-test--capture-events (execute-kbd-macro (kbd "[")))
              (should (= 1 (line-number-at-pos)))
              (with-current-buffer source (goto-char (point-min)) (insert "inserted\n"))
              (emacsvox-agent-shell-test--capture-events (execute-kbd-macro (kbd "RET")))
              (should (eq source (current-buffer)))
              (should (= (point) (line-beginning-position)))
              (should (looking-at "one"))
              (should-not (buffer-live-p review)))
          (when (buffer-live-p review) (kill-buffer review))
          (dolist (buffer (list source other))
            (with-current-buffer buffer (agent-shell-annotation-mode -1))
            (kill-buffer buffer)))))))

(ert-deftest emacsvox-agent-shell-block-navigation-selects-and-repeats ()
  "Interactive navigation should remember completion and enable repeat keys."
  (let ((emacsvox-agent-shell--block-navigation-type 'agent-response)
        activated-map)
    (emacsvox-agent-shell-test--with-semantic-blocks
      (goto-char (point-min))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (&rest _)
                       (should completion-ignore-case)
                       "plan"))
                    ((symbol-function 'set-transient-map)
                     (lambda (map &rest _)
                       (setq activated-map map))))
            (call-interactively
             #'emacsvox-agent-shell-next-block-of-type)))
        '((stop nil)
          (icon large-movement)
          (speak "Plan. One step"))))
      (should (eq emacsvox-agent-shell--block-navigation-type 'plan))
      (should (eq activated-map emacsvox-agent-shell--block-repeat-map))
      (should
       (eq (lookup-key activated-map (kbd "]"))
           #'emacsvox-agent-shell-repeat-next-block))
      (should
       (eq (lookup-key activated-map (kbd "["))
           #'emacsvox-agent-shell-repeat-previous-block)))))

(ert-deftest emacsvox-agent-shell-block-selector-bracket-accepts-default ()
  "The invoking bracket should accept only an empty selector minibuffer."
  (let ((base-map (make-sparse-keymap)))
    (with-temp-buffer
      (use-local-map base-map)
      (emacsvox-agent-shell--block-type-minibuffer-setup "]")
      (should-not (eq (current-local-map) base-map))
      (should
       (eq (lookup-key (current-local-map) (kbd "]"))
           #'emacsvox-agent-shell--accept-block-type-default))
      (should-not (lookup-key base-map (kbd "]")))))
  (let (action)
    (cl-letf (((symbol-function 'minibuffer-contents-no-properties)
               (lambda () ""))
              ((symbol-function 'exit-minibuffer)
               (lambda () (setq action 'accept)))
              ((symbol-function 'self-insert-command)
               (lambda (&optional _count) (setq action 'insert))))
      (emacsvox-agent-shell--accept-block-type-default))
    (should (eq action 'accept)))
  (let ((last-command-event ?\]) action)
    (cl-letf (((symbol-function 'minibuffer-contents-no-properties)
               (lambda () "p"))
              ((symbol-function 'exit-minibuffer)
               (lambda () (setq action 'accept)))
              ((symbol-function 'self-insert-command)
               (lambda (&optional count)
                 (setq action (list 'insert count last-command-event)))))
      (emacsvox-agent-shell--accept-block-type-default))
    (should (equal action `(insert 1 ,?\])))))

(ert-deftest emacsvox-agent-shell-context-navigation-infers-current-type ()
  "Bare brackets should infer and skip the semantic block containing point."
  (let ((emacsvox-agent-shell--block-navigation-type 'plan)
        activated-map)
    (emacsvox-agent-shell-test--with-semantic-blocks
      (setq major-mode 'agent-shell-viewport-view-mode)
      (goto-char (point-min))
      (search-forward "second line")
      (backward-char 3)
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (cl-letf (((symbol-function 'set-transient-map)
                     (lambda (map &rest _)
                       (setq activated-map map))))
            (emacsvox-agent-shell-next-block-at-point)))
        '((stop nil)
          (icon large-movement)
          (speak "Second answer"))))
      (should (eq emacsvox-agent-shell--block-navigation-type
                  'agent-response))
      (should (eq activated-map emacsvox-agent-shell--block-repeat-map))
      (forward-char 3)
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (cl-letf (((symbol-function 'set-transient-map) #'ignore))
            (emacsvox-agent-shell-previous-block-at-point)))
        '((stop nil)
          (icon large-movement)
          (speak "First answer with a second line"))))
      (forward-char 3)
      (let ((origin (point)))
        (should
         (equal
          (emacsvox-agent-shell-test--capture-events
            (emacsvox-agent-shell-previous-block-at-point))
          '((icon warn-user)
            (speak "No earlier agent response block."))))
        (should (= (point) origin))))))

(ert-deftest emacsvox-agent-shell-context-navigation-prefers-nested-table ()
  "A rendered table should win over its enclosing response at point."
  (let ((emacsvox-agent-shell-table-titles '(column))
        (emacsvox-agent-shell-table-data-position 'first))
    (emacsvox-agent-shell-test--with-rendered-table
        (concat "before\n"
                "| A | B |\n|---|---|\n| 1 | 2 |\n"
                "between\n"
                "| C | D |\n|---|---|\n| 3 | 4 |\n"
                "after\n")
      (put-text-property
       (point-min) (point-max) 'agent-shell-ui-state
       '((:qualified-id . "1-agent_message_chunk")))
      (setq major-mode 'agent-shell-viewport-view-mode)
      (goto-char (point-min))
      (search-forward "1")
      (backward-char 1)
      (should
       (eq (plist-get (emacsvox-agent-shell--block-location-at-point) :type)
           'table))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (cl-letf (((symbol-function 'set-transient-map) #'ignore))
            (emacsvox-agent-shell-next-block-at-point)))
        '((stop nil)
          (icon open-object)
          (speak "Table, 1 data row, 2 columns. C."))))
      (should (eq emacsvox-agent-shell--block-navigation-type 'table)))))

(ert-deftest emacsvox-agent-shell-source-block-locations-are-semantic ()
  "Rendered fenced blocks should expose body, language, and panel bounds."
  (emacsvox-agent-shell-test--with-rendered-source-blocks
    (setq major-mode 'agent-shell-mode)
    (let ((locations (emacsvox-agent-shell--source-block-locations)))
      (should (= 2 (length locations)))
      (should (equal (mapcar (lambda (item) (plist-get item :language))
                             locations)
                     '("elisp" "python")))
      (should (equal (mapcar (lambda (item) (plist-get item :line-count))
                             locations)
                     '(2 1)))
      (should
       (equal (mapcar (lambda (item) (plist-get item :body)) locations)
              '("(message \"hello\")\n(+ 1 2)"
                "print(\"hello\")")))
      (dolist (location locations)
        (should (< (plist-get location :start)
                   (plist-get location :position)))
        (should (> (plist-get location :end)
                   (plist-get location :position)))
        (should
         (get-text-property
          (plist-get location :position)
          'agent-shell-markdown-source-block-body)))
      (put-text-property
       (point-min) (point-max) 'agent-shell-ui-state
       '((:qualified-id . "1-agent_message_chunk")))
      (put-text-property
       (point-min) (point-max) 'agent-shell-ui-section 'body)
      (goto-char (point-min))
      (search-forward "elisp")
      (should
       (eq (plist-get (emacsvox-agent-shell--block-location-at-point) :type)
           'source-block)))
    (should
     (equal
      (emacsvox-agent-shell--source-block-summary
       '(:language nil :line-count 1))
      "Source block, 1 line."))))

(ert-deftest emacsvox-agent-shell-source-block-navigation-is-concise ()
  "Source selection and inferred repeat should speak summaries and boundaries."
  (let ((emacsvox-agent-shell--block-navigation-type 'agent-response)
        activated-map)
    (emacsvox-agent-shell-test--with-rendered-source-blocks
      (setq major-mode 'agent-shell-viewport-view-mode)
      (goto-char (point-min))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (&rest _) "Source block"))
                    ((symbol-function 'set-transient-map)
                     (lambda (map &rest _)
                       (setq activated-map map))))
            (call-interactively
             #'emacsvox-agent-shell-next-block-of-type)))
        '((stop nil)
          (icon open-object)
          (speak "elisp source block, 2 lines."))))
      (should (eq emacsvox-agent-shell--block-navigation-type 'source-block))
      (should (eq activated-map emacsvox-agent-shell--block-repeat-map))
      (goto-char (point-min))
      (search-forward "elisp")
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (cl-letf (((symbol-function 'set-transient-map) #'ignore))
            (emacsvox-agent-shell-next-block-at-point)))
        '((stop nil)
          (icon open-object)
          (speak "python source block, 1 line."))))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (emacsvox-agent-shell--jump-block-of-type
           'source-block 'forward))
        '((icon warn-user)
          (speak "No later source block."))))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (emacsvox-agent-shell--jump-block-of-type
           'source-block 'backward))
        '((stop nil)
          (icon open-object)
          (speak "elisp source block, 2 lines.")))))))

(ert-deftest emacsvox-agent-shell-source-block-speech-protects-language-and-code ()
  "Read the current code and language without saving protected words."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "before\n```orchid\nApple Pears Muted Mask Fern Lime\n```\nafter\n")
      (agent-shell-markdown-replace-markup)
      (setq major-mode 'agent-shell-mode)
      (emacsvox-agent-shell-test--mark-words)
      (goto-char (point-min))
      (search-forward "orchid")
      (let ((label (make-overlay (- (point) 6) (point)))
            (voice-lock-mode t))
        (overlay-put label 'secret t)
        (search-forward "Apple")
        (let* ((out (emacsvox-test--command-output #'emacsvox-agent-shell-speak-source-block))
               (wire (car out)))
          (emacsvox-test--check-live-only out "orchid")
          (emacsvox-test--check-live-only out "Pears")
          (should (string-search "Apple" wire))
          (should (string-search "hidden password" wire))
          (should-not (string-match-p "Muted\\|Mask\\|Fern" wire)))
        (overlay-put label 'invisible t)
        (goto-char (point-min))
        (cl-letf (((symbol-function 'set-transient-map) #'ignore)
                  ((symbol-function 'emacsvox-agent-shell--read-block-type)
                   (lambda (&rest _) 'source-block)))
          (let ((out (emacsvox-test--command-output #'emacsvox-agent-shell-next-block-of-type)))
            (should (string-search "Source block" (car out)))
            (should-not (string-search "orchid" (prin1-to-string out)))))))))

(ert-deftest emacsvox-agent-shell-source-block-read-and-copy-use-public-body ()
  "Explicit source commands should read voiced code and copy its plain body."
  (emacsvox-agent-shell-test--with-rendered-source-blocks
    (setq major-mode 'agent-shell-mode)
    (goto-char (point-min))
    (search-forward "(message")
    (backward-char (length "(message"))
    (let* ((events
            (emacsvox-agent-shell-test--capture-events
              (call-interactively
               #'emacsvox-agent-shell-speak-source-block)))
           (speech (cadr (nth 2 events))))
      (should
       (equal events
              '((stop nil)
                (icon item)
                (speak
                 "elisp source block, 2 lines. (message \"hello\")\n(+ 1 2)"))))
      (should
       (eq (emacsvox-agent-shell-test--face-at-text
            speech "elisp source block")
           'agent-shell-markdown-source-block-language))
      (should
       (eq (emacsvox-agent-shell-test--face-at-text speech "(message")
           'agent-shell-markdown-source-block)))
    (let ((kill-ring nil)
          (kill-ring-yank-pointer nil))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (call-interactively
           #'emacsvox-agent-shell-copy-source-block))
        '((message "Code block copied")
          (icon yank-object)
          (speak "Copied source block"))))
      (should (equal (current-kill 0) "(message \"hello\")\n(+ 1 2)")))))

(ert-deftest emacsvox-agent-shell-adjacent-source-blocks-stay-distinct ()
  "Read, copy, and navigation must select each adjacent rendered block."
  (dolist (bodies '(("echo one" "echo two") ("echo same" "echo same")))
    (dolist (streamed '(nil t))
      (with-temp-buffer
        (setq major-mode 'agent-shell-mode)
        (insert "before\n")
        (let ((chunks (mapcar (lambda (body) (format "```sh\n%s\n```\n" body))
                              bodies))
              (kill-ring nil) (kill-ring-yank-pointer nil))
          (dolist (chunk (if streamed chunks (list (apply #'concat chunks))))
            (goto-char (point-max))
            (insert chunk)
            (agent-shell-markdown-replace-markup))
          (let ((locations (emacsvox-agent-shell--source-block-locations)))
            (should (equal (mapcar (lambda (item) (plist-get item :body)) locations)
                           bodies))
            (should (<= (plist-get (car locations) :end)
                        (plist-get (cadr locations) :start)))
            (dolist (location locations)
              (should (< (plist-get location :start)
                         (plist-get location :position)))
              ;; Headers, bodies, and panel padding belong to the same block.
              (dolist (position (list (plist-get location :start)
                                     (plist-get location :position)
                                     (1- (plist-get location :end))))
                (goto-char position)
                (should (= (plist-get (emacsvox-agent-shell--source-block-at-point)
                                      :position)
                           (plist-get location :position)))
                (emacsvox-agent-shell-test--capture-events
                  (emacsvox-agent-shell-copy-source-block))
                (should (equal (current-kill 0) (plist-get location :body)))
                (let ((events (emacsvox-agent-shell-test--capture-events
                                (emacsvox-agent-shell-speak-source-block))))
                  (should (equal (cadr (assq 'speak events))
                                 (concat "sh source block, 1 line. "
                                         (plist-get location :body)))))))
            (goto-char (plist-get (car locations) :position))
            ;; Direct calls bypass the command loop that clears repeat keys.
            (cl-letf (((symbol-function 'set-transient-map) #'ignore))
              (emacsvox-agent-shell-test--capture-events
                (emacsvox-agent-shell-next-source-block))
              (should (= (point) (plist-get (cadr locations) :position)))
              (emacsvox-agent-shell-test--capture-events
                (emacsvox-agent-shell-previous-source-block))
              (should (= (point) (plist-get (car locations) :position))))))))))

(ert-deftest emacsvox-agent-shell-yank-dwim-speaks-interactive-text-once ()
  "Agent Shell text paste should inherit yank speech and prefix handling."
  (require 'emacsvox-advice)
  (emacsvox-agent-shell--install-advice)
  (with-temp-buffer
    (let ((kill-ring '("first paste" "second paste"))
          (kill-ring-yank-pointer nil)
          (interprogram-paste-function nil))
      (cl-letf (((symbol-function 'window-system) (lambda (&optional _) nil)))
        (should (equal (assq-delete-all
                        'message (emacsvox-agent-shell-test--capture-events
                                   (call-interactively #'agent-shell-yank-dwim)))
                       '((icon yank-object) (speak "first paste"))))
        (should (equal (buffer-string) "first paste"))
        (let ((current-prefix-arg 2))
          (should (equal (assq-delete-all
                          'message (emacsvox-agent-shell-test--capture-events
                                     (call-interactively #'agent-shell-yank-dwim)))
                         '((icon yank-object) (speak "second paste")))))
        (should (equal (buffer-string) "first pastesecond paste"))
        (should-not (assq-delete-all
                     'message (emacsvox-agent-shell-test--capture-events
                                (agent-shell-yank-dwim))))))))

(ert-deftest emacsvox-agent-shell-yank-dwim-image-does-not-speak-old-region ()
  "An image paste should not be mistaken for a text yank."
  (require 'emacsvox-advice)
  (emacsvox-agent-shell--install-advice)
  (with-temp-buffer
    (insert "old text")
    (set-mark (point-min))
    (cl-letf (((symbol-function 'window-system) (lambda (&optional _) 'x))
              ((symbol-function 'agent-shell--dot-subdir)
               (lambda (&rest _) "/unused"))
              ((symbol-function 'agent-shell--save-clipboard-image)
               (lambda (&rest _) "/unused/image.png"))
              ((symbol-function 'agent-shell--get-files-context)
               (lambda (&rest _) "image context"))
              ((symbol-function 'agent-shell--shell-buffer) #'current-buffer)
              ((symbol-function 'agent-shell-insert)
               (lambda (&rest args) (insert (plist-get args :text)))))
      (let ((events (emacsvox-agent-shell-test--capture-events
                      (call-interactively #'agent-shell-yank-dwim))))
        (should-not (member '(icon yank-object) events))
        (should-not (string-search "old text" (format "%S" events))))
      (should (equal (buffer-string) "old textimage context")))))

(ert-deftest emacsvox-agent-shell-source-navigation-expands-parent ()
  "A hidden source target should expand its collapsed enclosing group."
  (emacsvox-agent-shell-test--with-rendered-source-blocks
    (setq major-mode 'agent-shell-mode)
    (let* ((source (car (emacsvox-agent-shell--source-block-locations)))
           (position (plist-get source :position))
           toggled)
      (put-text-property
       position (plist-get source :end) 'agent-shell-ui-state
       '((:qualified-id . "tool-source") (:group-id . "group-1")))
      (put-text-property position (plist-get source :end) 'invisible 'hidden)
      (add-to-invisibility-spec 'hidden)
      (goto-char (point-min))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (cl-letf
              (((symbol-function
                 'emacsvox-agent-shell--fragment-location-by-id)
                (lambda (&rest _)
                  (list :position (point-min)
                        :state
                        '((:qualified-id . "group-1")
                          (:collapsed . t)))))
               ((symbol-function 'agent-shell-ui-toggle-fragment)
                (lambda ()
                  (setq toggled t)
                  (remove-text-properties
                   (point-min) (point-max) '(invisible nil)))))
            (emacsvox-agent-shell--jump-block-of-type
             'source-block 'forward)))
        '((stop nil)
          (icon open-object)
          (speak "elisp source block, 2 lines."))))
      (should toggled)
      (should (= (point) position))
      (should-not (invisible-p position)))))

(ert-deftest emacsvox-agent-shell-repeat-brackets-at-live-prompt ()
  "A repeated response jump can land in an editable prompt with its map active."
  (dolist (busy '(nil t))
    (dolist (activation '(automatic explicit))
      (save-window-excursion
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (insert "Start\n")
          (agent-shell-ui-update-fragment
           (agent-shell-ui-make-fragment-model
            :namespace-id "1" :block-id "1-agent_message_chunk" :body "Answer")
           :expanded t :navigation 'never)
          (goto-char (point-max))
          (let ((inhibit-read-only t))
            (insert "\n")
            (set-text-properties (1- (point)) (point) nil))
          (let ((start (point)))
            (insert (propertize "Test> " 'font-lock-face 'comint-highlight-prompt))
            (setq-local comint-last-prompt (cons (copy-marker start) (copy-marker (point)))))
          (setq major-mode 'agent-shell-mode)
          (use-local-map agent-shell-mode-map)
          (setq emacsvox-agent-shell--speech-control-active t)
          (let ((emacsvox-agent-shell-input-activation activation)
                (emacsvox-agent-shell--input-editing nil))
            (cl-letf (((symbol-function 'shell-maker-busy) (lambda (&rest _) busy)))
              (goto-char (point-min))
              (emacsvox-agent-shell-test--capture-events
                (execute-kbd-macro "j]"))
              (should (= (point) (point-max)))
              (should (eq (key-binding "[") 'emacsvox-agent-shell-repeat-previous-block))
              (emacsvox-agent-shell-test--capture-events
                (execute-kbd-macro "[]"))
              (should (equal (buffer-substring-no-properties
                              (cdr comint-last-prompt) (point-max))
                             (if (eq activation 'automatic) "[]" "")))
              ;; End the real transient map before leaving the buffer.
              (emacsvox-agent-shell-test--capture-events
                (execute-kbd-macro (kbd "C-a"))))))))))

(ert-deftest emacsvox-agent-shell-context-navigation-preserves-input ()
  "Contextual navigation keys should self-insert in both prompt editors."
  (dolist (case `((agent-shell-mode ,agent-shell-mode-map "[]tThHkKuUlLeEjJ")
                  (agent-shell-viewport-edit-mode
                   ,agent-shell-viewport-edit-mode-map "[]tThHkKuUlLeEjJ")))
    (let ((buffer (generate-new-buffer " *agent-shell-bracket-input-test*")))
      (unwind-protect
          (save-window-excursion
            (switch-to-buffer buffer)
            (setq major-mode (nth 0 case))
            (use-local-map (nth 1 case))
            (when (derived-mode-p 'agent-shell-mode)
              (insert "Test> ")
              (setq-local comint-last-prompt
                          (cons (copy-marker (point-min))
                                (copy-marker (point)))))
            (setq emacsvox-agent-shell--speech-control-active t)
            (cl-letf (((symbol-function 'shell-maker-busy) (lambda () nil))
                      ((symbol-function 'shell-maker-point-at-last-prompt-p)
                       (lambda () t)))
              (execute-kbd-macro (kbd (nth 2 case))))
            (should (equal (buffer-substring
                            (if comint-last-prompt (cdr comint-last-prompt)
                              (point-min))
                            (point-max))
                           (nth 2 case))))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))

(ert-deftest emacsvox-agent-shell-context-navigation-selects-at-plain-text ()
  "Contextual navigation should select a type at unclassified transcript text."
  (let ((emacsvox-agent-shell--block-navigation-type 'plan)
        (minibuffer-setup-hook nil)
        activated-map accept-command default-value)
    (emacsvox-agent-shell-test--with-semantic-blocks
      (setq major-mode 'agent-shell-viewport-view-mode)
      (goto-char (point-min))
      (should-not (emacsvox-agent-shell--block-location-at-point))
      (let ((last-command-event ?\]))
        (should
         (equal
          (emacsvox-agent-shell-test--capture-events
            (cl-letf
                (((symbol-function 'completing-read)
                  (lambda (&rest arguments)
                    (should completion-ignore-case)
                    (setq default-value (nth 6 arguments))
                    (with-temp-buffer
                      (use-local-map (make-sparse-keymap))
                      (funcall (car minibuffer-setup-hook))
                      (setq accept-command
                            (lookup-key (current-local-map) (kbd "]"))))
                    "plan"))
                 ((symbol-function 'set-transient-map)
                  (lambda (map &rest _)
                    (setq activated-map map))))
              (emacsvox-agent-shell-next-block-at-point)))
          '((stop nil)
            (icon large-movement)
            (speak "Plan. One step")))))
      (should (equal default-value "Plan"))
      (should
       (eq accept-command
           #'emacsvox-agent-shell--accept-block-type-default))
      (should (eq emacsvox-agent-shell--block-navigation-type 'plan))
      (should
       (eq activated-map emacsvox-agent-shell--block-repeat-map)))))

(ert-deftest emacsvox-agent-shell-block-navigation-has-viewport-fallback ()
  "Plain viewport responses should remain typed navigation targets."
  (with-temp-buffer
    (insert
     (propertize "Question\n\n" 'agent-shell-viewport-prompt t))
    (let ((response-position (point)))
      (insert "Plain answer")
      (setq major-mode 'agent-shell-viewport-view-mode)
      (goto-char (point-min))
      (should
       (equal
        (mapcar
         (lambda (location) (plist-get location :type))
         (emacsvox-agent-shell--block-locations))
        '(user-prompt agent-response)))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (emacsvox-agent-shell--jump-block-of-type
           'agent-response 'forward))
        '((stop nil)
          (icon large-movement)
          (speak "Plain answer"))))
      (should (= (point) response-position)))))

(ert-deftest emacsvox-agent-shell-block-navigation-selects-rendered-tables ()
  "Rendered tables should be selectable without reading every cell."
  (let ((emacsvox-agent-shell-table-titles '(column))
        (emacsvox-agent-shell-table-data-position 'first))
    (emacsvox-agent-shell-test--with-rendered-table
        (concat "before\n"
                "| A | B |\n|---|---|\n| 1 | 2 |\n"
                "between\n"
                "| C | D |\n|---|---|\n| 3 | 4 |\n"
                "after\n")
      (setq major-mode 'agent-shell-mode)
      (should
       (= 2
          (length
           (seq-filter
            (lambda (location)
              (eq (plist-get location :type) 'table))
            (emacsvox-agent-shell--block-locations)))))
      (goto-char (point-min))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (emacsvox-agent-shell--jump-block-of-type 'table 'forward)
          (emacsvox-agent-shell--jump-block-of-type 'table 'forward))
        '((stop nil)
          (icon open-object)
          (speak "Table, 1 data row, 2 columns. A.")
          (stop nil)
          (icon open-object)
          (speak "Table, 1 data row, 2 columns. C."))))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (emacsvox-agent-shell--jump-block-of-type 'table 'backward))
        '((stop nil)
          (icon open-object)
          (speak "Table, 1 data row, 2 columns. 2, B.")))))))

(ert-deftest emacsvox-agent-shell-table-letter-keys-navigate-transcripts ()
  "Table keys skip the current table, announce entry, and respect boundaries."
  (dolist (mode '(agent-shell-mode agent-shell-viewport-view-mode))
    (save-window-excursion
      (emacsvox-agent-shell-test--with-rendered-table
          (concat "before\n"
                  "| A | B |\n|---|---|\n| 1 | 2 |\n"
                  "between\n"
                  "| C | D |\n|---|---|\n| 3 | 4 |\n"
                  "after\n")
        (switch-to-buffer (current-buffer))
        (setq major-mode mode)
        (use-local-map (if (eq mode 'agent-shell-mode) agent-shell-mode-map
                         agent-shell-viewport-view-mode-map))
        (emacsvox-agent-shell--table-navigation-setup)
        (goto-char (point-min))
        (let ((source (buffer-string)))
          (cl-letf (((symbol-function 'set-transient-map) #'ignore))
            (dolist (step '(("t" "A") ("t" "C") ("T" "2")
                            ("t" "C")))
              (let* ((events (emacsvox-agent-shell-test--capture-events
                               (execute-kbd-macro (kbd (car step)))))
                     (speech (seq-filter (lambda (event) (eq (car event) 'speak))
                                         events)))
                (should (looking-at (cadr step)))
                (should (= (length speech) 1))
                (should (string-prefix-p "Table," (cadar speech)))
                (should emacsvox-agent-shell--table-navigation-active)))
            ;; From inside the last table, report the boundary without moving.
            (forward-char 1)
            (let ((origin (point)))
              (should
               (equal (seq-remove
                       (lambda (event) (eq (car event) 'message))
                       (emacsvox-agent-shell-test--capture-events
                         (execute-kbd-macro (kbd "t"))))
                      '((icon warn-user) (speak "No later table block."))))
              (should (= (point) origin)))
            ;; From inside the first table, backward skips the whole table.
            (emacsvox-agent-shell-test--capture-events
              (execute-kbd-macro (kbd "T")))
            (let ((origin (point)))
              (should
               (equal (seq-remove
                       (lambda (event) (eq (car event) 'message))
                       (emacsvox-agent-shell-test--capture-events
                         (execute-kbd-macro (kbd "T"))))
                      '((icon warn-user) (speak "No earlier table block."))))
              (should (= (point) origin))))
          (should (equal-including-properties source (buffer-string))))
        (emacsvox-agent-shell--table-navigation-cleanup)))))

(ert-deftest emacsvox-agent-shell-letter-navigation-finds-agent-responses ()
  "Response keys skip other block types and announce the destination body."
  (dolist (mode '(agent-shell-mode agent-shell-viewport-view-mode))
    (save-window-excursion
      (emacsvox-agent-shell-test--with-semantic-blocks
        (switch-to-buffer (current-buffer))
        (setq major-mode mode)
        (use-local-map (if (eq mode 'agent-shell-mode) agent-shell-mode-map
                         agent-shell-viewport-view-mode-map))
        (setq emacsvox-agent-shell--speech-control-active t)
        (goto-char (point-min))
        (let ((source (buffer-string)))
          (cl-letf (((symbol-function 'set-transient-map) #'ignore))
            (dolist (case '(("j" "First answer with a second line")
                            ("j" "Second answer")
                            ("j" "No later agent response block.")
                            ("j" "No later agent response block.")
                            ("J" "Second answer")
                            ("J" "First answer with a second line")
                            ("J" "No earlier agent response block.")))
              (let* ((origin (point))
                     (events (emacsvox-agent-shell-test--capture-events
                               (execute-kbd-macro (kbd (car case)))))
                     (speech (seq-filter (lambda (event) (eq (car event) 'speak))
                                         events)))
                (should (equal speech (list (list 'speak (cadr case)))))
                (cond
                 ((equal (cadr case) "No later agent response block.")
                  (should (= (point) (point-max))))
                 ((string-prefix-p "No " (cadr case))
                  (should (= origin (point))))
                 (t
                  (should (eq (plist-get
                               (emacsvox-agent-shell--block-location-at-point)
                               :type) 'agent-response)))))))
          (should (equal-including-properties source (buffer-string))))))))

(ert-deftest emacsvox-agent-shell-letter-response-navigation-skips-enclosing-answer ()
  "Backward response navigation skips the answer containing code or a table."
  (dolist (mode '(agent-shell-mode agent-shell-viewport-view-mode))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (insert "start\n")
        (emacsvox-agent-shell-test--render-response-section
         :namespace-id "turn" :block-id "1-agent_message_chunk" :body "First answer")
        (emacsvox-agent-shell-test--render-response-section
         :namespace-id "turn" :block-id "2-agent_message_chunk"
         :body "Second answer\n| A | B |\n|---|---|\n| cell | data |\n\n```elisp\n(+ 1 2)\n```\n")
        (setq major-mode mode)
        (use-local-map (if (eq mode 'agent-shell-mode) agent-shell-mode-map
                         agent-shell-viewport-view-mode-map))
        (setq emacsvox-agent-shell--speech-control-active t)
        (cl-letf (((symbol-function 'set-transient-map) #'ignore))
          (dolist (text '("cell" "(+ 1 2)"))
            (goto-char (point-min))
            (search-forward text)
            (backward-char 1)
            (let ((events (emacsvox-agent-shell-test--capture-events (execute-kbd-macro (kbd "J")))))
              (should (string-match-p "First answer" (cadr (assq 'speak events)))))
            (should (equal "turn-1-agent_message_chunk"
                           (map-elt (get-text-property (point) 'agent-shell-ui-state)
                                    :qualified-id)))))))))

(ert-deftest emacsvox-agent-shell-letter-navigation-finds-rendered-content ()
  "Letters skip whole headings, links, and source blocks in either view."
  (dolist (mode '(agent-shell-mode agent-shell-viewport-view-mode))
    (save-window-excursion
      (emacsvox-agent-shell-test--with-rendered-table
          (concat "before\n# First **bold** heading\n"
                  "See [first link](https://example.org/one).\n"
                  "```elisp\n(+ 1 2)\n```\n"
                  "## Second heading\n"
                  "See [second link](https://example.org/two).\n"
                  "```python\nprint(1)\n```\nafter\n")
        (switch-to-buffer (current-buffer))
        (setq major-mode mode)
        (use-local-map (if (eq mode 'agent-shell-mode) agent-shell-mode-map
                         agent-shell-viewport-view-mode-map))
        (setq emacsvox-agent-shell--speech-control-active t)
        (goto-char (point-min))
        (let ((source (buffer-string)))
          (cl-letf (((symbol-function 'set-transient-map) #'ignore))
            (dolist (case '(("h" "First bold heading" "First bold heading")
                            ("h" "Second heading" "Second heading")
                            ("H" "First bold heading" "First bold heading")
                            ("l" "first link")
                            ("l" "second link")
                            ("L" "first link")
                            ("k" "(+ 1 2)" "elisp source block, 1 line.")
                            ("k" "print(1)" "python source block, 1 line.")
                            ("K" "(+ 1 2)" "elisp source block, 1 line.")))
              (let* ((events (emacsvox-agent-shell-test--capture-events
                               (execute-kbd-macro (kbd (car case)))))
                     (speech (seq-filter (lambda (event) (eq (car event) 'speak))
                                         events)))
                (should (looking-at (regexp-quote (nth 1 case))))
                (should (equal speech
                               (list (list 'speak
                                           (if (member (car case) '("l" "L"))
                                               (format "%s, link. Press Return to open." (nth 1 case))
                                             (nth 2 case))))))))
          (should (equal-including-properties source (buffer-string)))))))))

(ert-deftest emacsvox-agent-shell-letter-links-silence-duplicate-sensor-hints ()
  "Link keys speak one action, keeping sensor hints visible and alerts audible."
  (require 'emacsvox-advice)
  (dolist (mode '(agent-shell-mode agent-shell-viewport-view-mode))
    (dolist (case '(("l" "https://example.com")
                    ("L" "https://example.com")
                    ("l" nil)
                    ("L" nil)))
      (save-window-excursion
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (insert (format "before\n[docs](%s)\nafter\n"
                          (or (nth 1 case)
                              (expand-file-name
                               "VERSION" emacsvox-agent-shell-test--repository-directory))))
          (agent-shell-markdown-replace-markup)
          (setq major-mode mode)
          (use-local-map (if (eq mode 'agent-shell-mode) agent-shell-mode-map
                           agent-shell-viewport-view-mode-map))
          (setq emacsvox-agent-shell--speech-control-active t)
          (cursor-sensor-mode 1)
          (emacsvox-agent-shell--vertical-toggle-hint-setup)
          (setq-local ems--message-filter "Decrypting")
          (goto-char (if (equal (car case) "l") (point-min) (point-max)))
          (cursor-sensor--detect)
          (let ((emacsvox-speak-messages t)
                (emacsvox-last-message "")
                (inhibit-message nil)
                (real-message (symbol-function 'message))
                (real-current-message (symbol-function 'current-message))
                echoed events)
            (setq events
                  (emacsvox-agent-shell-test--capture-events
                    ;; Batch has no echo area: supply its contents while using
                    ;; the real speech policy.  Graphical runs use both unchanged.
                    (cl-letf (((symbol-function 'current-message)
                               (lambda () (if (display-graphic-p)
                                              (funcall real-current-message)
                                            echoed)))
                              ((symbol-function 'message)
                               (lambda (&rest arguments)
                                 (if (display-graphic-p)
                                     ;; Macro playback suppresses the echo area;
                                     ;; display messages as a real keypress does.
                                     (let ((executing-kbd-macro nil))
                                       (apply real-message arguments)
                                       (setq echoed (funcall real-current-message)))
                                   (emacsvox--message-around
                                    (lambda (format-string &rest args)
                                      (setq echoed
                                            (apply #'format-message format-string args)))
                                    arguments))))
                              ((symbol-function 'set-transient-map) #'ignore))
                      (execute-kbd-macro (kbd (car case)))
                      (should (equal echoed
                                     (concat "Press RET to open: "
                                             (get-text-property
                                              (point) 'agent-shell-markdown-url))))
                      (should (equal ems--message-filter "Decrypting"))
                      (message "Agent needs approval"))))
            (should (equal (seq-filter (lambda (event) (eq (car event) 'notify)) events)
                           '((notify "Agent needs approval"))))
            (should (equal (seq-filter (lambda (event) (eq (car event) 'speak)) events)
                           (list (list 'speak "docs, link. Press Return to open."))))))))))

(ert-deftest emacsvox-agent-shell-link-entry-silences-url-notifications ()
  "Ordinary motion reads links without a second voice; copying stays audible."
  (require 'emacsvox-advice)
  (dolist (mode '(agent-shell-mode agent-shell-viewport-view-mode))
    (dolist (key '("C-n" "C-p" "C-f" "M-f" "M-b" "redisplay"))
      (save-window-excursion
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (let ((url "https://example.org/a/long/path?one=two&three=four")
                (line-move-visual (display-graphic-p))
                (kill-ring nil) (kill-ring-yank-pointer nil))
            (insert (format "before\n[docs](%s)\nafter\n" url))
            (agent-shell-markdown-replace-markup)
            (setq major-mode mode)
            (use-local-map (symbol-value (intern (format "%s-map" mode))))
            (setq emacsvox-agent-shell--speech-control-active t)
            (cursor-sensor-mode 1)
            (emacsvox-agent-shell--vertical-toggle-hint-setup)
            (setq-local ems--message-filter "Decrypting")
            (goto-char (point-min))
            (cond ((member key '("C-p" "M-b")) (forward-line 2))
                  ((equal key "C-f") (end-of-line)))
            (cursor-sensor--detect)
            (let ((emacsvox-speak-messages t) (emacsvox-last-message "")
                  (inhibit-message nil)
                  (real-message (symbol-function 'message))
                  (real-current-message (symbol-function 'current-message))
                  echoed events letter)
              (setq events
                    (emacsvox-agent-shell-test--capture-events
                      (cl-letf (((symbol-function 'tts-letter)
                                 (lambda (text) (setq letter text)))
                                ((symbol-function 'current-message)
                                 (lambda () (if (display-graphic-p)
                                                (funcall real-current-message) echoed)))
                                ((symbol-function 'message)
                                 (lambda (&rest arguments)
                                   (if (display-graphic-p)
                                       (let ((executing-kbd-macro nil))
                                         (apply real-message arguments)
                                         (setq echoed (funcall real-current-message)))
                                     (emacsvox--message-around
                                      (lambda (format-string &rest args)
                                        (setq echoed (apply #'format-message format-string args)))
                                      arguments)))))
                        (if (equal key "redisplay")
                            (let ((window (selected-window)))
                              (forward-line 1)
                              ;; Redisplay can invoke a sensor for another buffer.
                              (with-temp-buffer (cursor-sensor--detect window)))
                          (execute-kbd-macro (kbd key)))
                        (should (equal (get-text-property (point) 'agent-shell-markdown-url) url))
                        (should (equal echoed (concat "Press RET to open: " url)))
                        (should (equal ems--message-filter "Decrypting"))
                        (call-interactively #'display-local-help)
                        (call-interactively #'agent-shell-copy-link-url-at-point)
                        (message "Agent needs approval"))))
              (should (equal (seq-filter (lambda (event) (eq (car event) 'notify)) events)
                             (list (list 'notify (help-at-pt-kbd-string))
                                   (list 'notify (concat "Link copied: " url))
                                   '(notify "Agent needs approval"))))
              (unless (equal key "redisplay")
                (ert-info ((format "%s in %s" key mode))
                  (if (equal key "C-f")
                      (should (equal letter "d"))
                    (should (assq 'speak events)))))
              (should (equal (car kill-ring) url)))))))))

(ert-deftest emacsvox-agent-shell-link-sensor-filter-scope ()
  "Only active shell and view links suppress their automatic URL hint."
  (require 'emacsvox-advice)
  (dolist (case '((agent-shell-mode t nil)
                  (agent-shell-viewport-view-mode t nil)
                  (agent-shell-mode nil t)
                  (agent-shell-viewport-edit-mode t t)
                  (fundamental-mode t t)))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (insert (propertize "docs" 'agent-shell-markdown-url "https://example.org/"))
        (goto-char (point-min))
        (setq major-mode (car case)
              emacsvox-agent-shell--speech-control-active (cadr case))
        (let ((emacsvox-speak-messages t) (emacsvox-last-message "")
              (ems--message-filter "Decrypting") echoed)
          (let ((events
                 (emacsvox-agent-shell-test--capture-events
                   (cl-letf (((symbol-function 'current-message) (lambda () echoed)))
                     (emacsvox-agent-shell--link-sensor-around
                      (lambda (&optional _window)
                        (emacsvox--message-around
                         (lambda (format-string &rest args)
                           (setq echoed (apply #'format-message format-string args)))
                         '("%s" "Press RET to open: https://example.org/"))))))))
            (should (equal echoed "Press RET to open: https://example.org/"))
            (should (eq (not (null (assq 'notify events))) (nth 2 case)))
            (should (equal ems--message-filter "Decrypting"))))))))

(ert-deftest emacsvox-agent-shell-letter-navigation-skips-current-and-hidden ()
  "Inline styling and hidden content must not create extra destinations."
  (emacsvox-agent-shell-test--with-rendered-table
      (concat "before\n# First **bold** heading\n"
              "[first](https://example.org/1)\n"
              "# Hidden heading\n[hidden](https://example.org/2)\n"
              "# Last heading\n[last](https://example.org/3)\nafter\n")
    (setq major-mode 'agent-shell-mode)
    (setq-local case-fold-search nil)
    (goto-char (point-min))
    (search-forward "Hidden heading")
    (let ((start (match-beginning 0)))
      (search-forward "hidden")
      (put-text-property start (point) 'invisible t))
    (cl-letf (((symbol-function 'set-transient-map) #'ignore))
      (dolist (case '((heading "First bold heading" "Last heading")
                      (link "first" "last")))
        (goto-char (point-min))
        (search-forward (nth 1 case))
        (backward-char 2)
        (emacsvox-agent-shell-test--capture-events
          (emacsvox-agent-shell--navigate-block-at-point 'forward (car case)))
        (should (looking-at (nth 2 case)))
        (let ((origin (point)))
          (emacsvox-agent-shell-test--capture-events
            (should-not (emacsvox-agent-shell--jump-block-of-type
                         (car case) 'forward)))
          (should (= origin (point))))
        (forward-char 1)
        (emacsvox-agent-shell-test--capture-events
          (emacsvox-agent-shell--navigate-block-at-point 'backward (car case)))
        (should (looking-at (nth 1 case)))))))

(ert-deftest emacsvox-agent-shell-letter-navigation-finds-submitted-prompts ()
  "User-message navigation excludes the live editor and preserves its draft."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (setq major-mode 'agent-shell-mode)
      (use-local-map agent-shell-mode-map)
      (setq emacsvox-agent-shell--speech-control-active t)
      (insert "start\n")
      (dolist (text '("first" "second"))
        (insert (propertize "Agent> " 'font-lock-face 'agent-shell-prompt)
                text (propertize "\n" 'shell-maker--marker t)))
      (let ((start (point)))
        (insert (propertize "Agent> " 'font-lock-face 'comint-highlight-prompt))
        (setq-local comint-last-prompt
                    (cons (copy-marker start) (copy-marker (point))))
        (insert "draft"))
      (let ((source (buffer-string)))
        (goto-char (point-min))
        (cl-letf (((symbol-function 'set-transient-map) #'ignore))
          (dolist (case '(("u" "Agent> first") ("u" "Agent> second")
                          ("u" "Agent> second") ("U" "Agent> first")))
            (emacsvox-agent-shell-test--capture-events
              (execute-kbd-macro (kbd (car case))))
            (should (looking-at (cadr case)))))
        (should (equal-including-properties source (buffer-string)))))))

(ert-deftest emacsvox-agent-shell-letter-navigation-finds-failed-tools ()
  "Error keys include failed tools without matching failure words in output."
  (dolist (mode '(agent-shell-mode agent-shell-viewport-view-mode))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (insert "start\n")
        (dolist (case '(("good" "completed") ("bad" "failed")))
          (agent-shell-ui-update-fragment
           (agent-shell-ui-make-fragment-model
            :namespace-id "turn" :block-id (car case)
            :label-left (agent-shell--make-status-kind-label :status (cadr case))
            :label-right (car case) :body "Error: failed is just output text"
            :group-id "activity" :group-label "Activity")
           :navigation 'never :expanded nil))
        (agent-shell-ui-update-fragment
         (agent-shell-ui-make-fragment-model
          :namespace-id "turn" :block-id "failed-request-1" :body "Request failed")
         :navigation 'never :expanded t)
        (setq major-mode mode)
        (use-local-map (if (eq mode 'agent-shell-mode) agent-shell-mode-map
                         agent-shell-viewport-view-mode-map))
        (setq emacsvox-agent-shell--speech-control-active t)
        (goto-char (point-min))
        (cl-letf (((symbol-function 'set-transient-map) #'ignore))
          (dolist (case '(("e" "turn-bad") ("e" "turn-failed-request-1")
                          ("E" "turn-bad")))
            (emacsvox-agent-shell-test--capture-events
              (execute-kbd-macro (kbd (car case))))
            (should (equal (map-elt (get-text-property (point) 'agent-shell-ui-state)
                                   :qualified-id)
                           (cadr case)))
            (should-not (invisible-p (point)))))))))

(ert-deftest emacsvox-agent-shell-table-current-cell-title-and-copy-marks ()
  "Read current marks on cells and titles even after indexing the table."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (emacsvox-agent-shell-test--with-rendered-table
        (concat "| Fruit | Garden | Season |\n|---|---|---|\n"
                "| Orchid | Apple Pears Muted Mask Hidden | Winter |\n"
                "| Lime | Peach | Spring |\n")
      (switch-to-buffer (current-buffer))
      (let ((emacsvox-agent-shell-table-titles '(column row))
            (emacsvox-agent-shell-table-data-position 'first)
            (voice-lock-mode t)
            (kill-ring nil) (kill-ring-yank-pointer nil)
            (interprogram-cut-function nil) (interprogram-paste-function nil)
            marks)
        (goto-char (point-min))
        (search-forward "Apple")
        (let ((cell (emacsvox-agent-shell--table-snapshot)))
          (should (string-search "Pears" (emacsvox-agent-shell--table-cell-speech cell)))
          (save-excursion
            (pcase-dolist (`(,word ,key ,value)
                           '(("Pears" secret t) ("Orchid" secret t) ("Garden" secret t)
                             ("Peach" secret t) ("Muted" personality inaudible)
                             ("Hidden" invisible t)))
              (goto-char (point-min))
              (search-forward word)
              (let ((mark (make-overlay (- (point) (length word)) (point))))
                (overlay-put mark key value)
                (push mark marks))))
          (let ((speech (emacsvox-agent-shell--table-cell-speech cell)))
            (should-not (string-search "Hidden" speech))
            (should-not (get-text-property 0 'agent-shell-markdown-table-source speech))))
        (save-excursion
          (search-forward "Mask")
          (put-text-property (- (point) 4) (point) 'emacsvox-aural--password-source 'concealed))
        (dolist (cmd '(emacsvox-agent-shell-table-speak-cell
                       emacsvox-agent-shell-table-speak-row
                       emacsvox-agent-shell-table-speak-column))
          (let* ((out (emacsvox-test--command-output cmd)) (wire (car out)))
            (should (string-search "Apple" wire))
            (should (string-search "hidden password" wire))
            (dolist (word '("Muted" "Mask" "Hidden"))
              (should-not (string-search word wire)))
            (dolist (word '("Pears" "Orchid" "Garden"))
              (emacsvox-test--check-live-only out word))
            (when (eq cmd 'emacsvox-agent-shell-table-speak-column)
              (emacsvox-test--check-live-only out "Peach"))))
        (dolist (cmd '(emacsvox-agent-shell-table-copy-cell
                       emacsvox-agent-shell-table-copy-row
                       emacsvox-agent-shell-table-copy-column))
          (emacsvox-test--command-output cmd)
          (let* ((copy (car kill-ring))
                 (masked (emacsvox-aural--mask-passwords copy)))
            (should (string-search "Apple Pears Muted Mask Hidden" copy))
            (should (string-search "Apple" masked))
            (should-not (string-match-p "Pears\\|Orchid\\|Garden\\|Peach\\|Mask" masked))
            (should-not (text-property-not-all
                         0 (length copy) 'agent-shell-markdown-table-source nil copy))))
        (mapc #'delete-overlay marks)
        (let ((wire (car (emacsvox-test--command-output
                          #'emacsvox-agent-shell-table-speak-cell))))
          (should (string-search "Muted" wire))
          (should (string-search "Hidden" wire)))))))

(ert-deftest emacsvox-agent-shell-table-walk-and-exit-respect-current-marks ()
  "Browse a marked cell and leave it in both directions without exposing masks."
  (require 'emacsvox-test-speech)
  (dolist (mode '(agent-shell-mode agent-shell-viewport-view-mode))
    (save-window-excursion
      (emacsvox-agent-shell-test--with-rendered-table
          (concat "Orchid Pears Muted Mask Fern\n| Name | Garden |\n|---|---|\n"
                  "| Fruit | Apple Pears Muted Mask Fern Lime |\nPeach Pears Muted Mask Fern\n")
        (switch-to-buffer (current-buffer))
        (setq major-mode mode)
        (use-local-map (if (eq mode 'agent-shell-mode) agent-shell-mode-map
                         agent-shell-viewport-view-mode-map))
        (emacsvox-agent-shell--table-navigation-setup)
        (let ((voice-lock-mode t) (emacsvox-folded-content-feedback 'both))
          (emacsvox-agent-shell-test--mark-words)
          (goto-char (point-min))
          (search-forward "Apple")
          (emacsvox-agent-shell-test--capture-events
            (emacsvox-agent-shell--table-navigation-post-command))
          (let ((origin (point)))
            (pcase-dolist (`(,word ,expected ,letter)
                           '(("Pears" "Pears" "l {P}") ("Muted" nil nil)
                             ("Mask" "hidden password" "dot")
                             ("Fern" "Hidden text" "Hidden text") ("Lime" "Lime" "l {L}")))
              (goto-char origin)
              (search-forward word)
              (let ((target (- (point) (length word))))
                (goto-char (- target 2))
                (let* ((out (emacsvox-test--command-output #'forward-word))
                       (wire (car out)))
                  (should (= target (point)))
                  (when expected (should (string-search expected wire)))
                  (when (equal word "Pears") (emacsvox-test--check-live-only out word))
                  (should-not (string-match-p "Muted\\|Mask\\|Fern" wire)))
                (goto-char (1- target))
                (let ((wire (car (emacsvox-test--command-output #'forward-char))))
                  (should (= target (point)))
                  (when letter (should (string-search letter wire)))
                  (should-not (string-match-p "l {[MF]}" wire)))))
            (dolist (command '(emacsvox-agent-shell-table-exit-forward
                               emacsvox-agent-shell-table-exit-backward))
              (goto-char origin)
              (let* ((out (emacsvox-test--command-output command)) (wire (car out)))
                (emacsvox-test--check-live-only out "Pears")
                (should (string-search "hidden password" wire))
                (should (string-search "Hidden text" wire))
                (should-not (string-match-p "Muted\\|Mask\\|Fern" wire))))))
        (emacsvox-agent-shell--table-navigation-cleanup)))))

(ert-deftest emacsvox-agent-shell-table-cell-feedback-is-customizable ()
  "Table feedback should support every title set and both orderings."
  (emacsvox-agent-shell-test--with-rendered-table
      "| Name | Role |\n|---|---|\n| Alice | Engineer |\n"
    (goto-char (point-min))
    (search-forward "Engineer")
    (backward-char (length "Engineer"))
    (dolist (case '(((column) first "Engineer, Role.")
                    ((row) first "Engineer, Alice.")
                    ((column row) first "Engineer, Alice, Role.")
                    (nil first "Engineer.")
                    ((column row) last "Alice, Role, Engineer.")))
      (let ((emacsvox-agent-shell-table-titles (nth 0 case))
            (emacsvox-agent-shell-table-data-position (nth 1 case)))
        (should
         (equal
          (emacsvox-agent-shell-test--capture-events
            (emacsvox-agent-shell--table-cell-feedback))
          `((icon item) (speak ,(nth 2 case)))))))))

(ert-deftest emacsvox-agent-shell-table-speaking-method-is-interactive ()
  "The table selector should toggle each setting and announce full state."
  (let ((emacsvox-agent-shell-table-titles '(column))
        (emacsvox-agent-shell-table-data-position 'first)
        (keys '(?c ?r ?o ?c)))
    (cl-letf (((symbol-function 'read-char-choice)
               (lambda (prompt choices)
                 (should (string-prefix-p "Toggle table speech" prompt))
                 (should (equal choices '(?c ?r ?o)))
                 (pop keys))))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (call-interactively
           #'emacsvox-agent-shell-table-select-speaking-method))
        '((icon button)
          (speak
           "Table speech: data first; column titles off; row titles off."))))
      (should-not emacsvox-agent-shell-table-titles)
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (call-interactively
           #'emacsvox-agent-shell-table-select-speaking-method))
        '((icon button)
          (speak
           "Table speech: data first; column titles off; row titles on."))))
      (should (equal emacsvox-agent-shell-table-titles '(row)))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (call-interactively
           #'emacsvox-agent-shell-table-select-speaking-method))
        '((icon button)
          (speak
           "Table speech: titles first; column titles off; row titles on."))))
      (should (eq emacsvox-agent-shell-table-data-position 'last))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (call-interactively
           #'emacsvox-agent-shell-table-select-speaking-method))
        '((icon button)
          (speak
           "Table speech: titles first; column titles on; row titles on."))))
      (should (equal emacsvox-agent-shell-table-titles '(column row)))
      (should-not keys))))

(ert-deftest emacsvox-agent-shell-table-context-describes-header-and-data ()
  "Manual table context should distinguish headers from one-based data rows."
  (emacsvox-agent-shell-test--with-rendered-table
      (concat "| Name | Role | Notes |\n"
              "|---|---|---|\n"
              "| Alice | Engineer | Builds |\n"
              "| Bob | Reviewer | Checks |\n")
    (goto-char (point-min))
    (search-forward "Role")
    (backward-char (length "Role"))
    (should
     (equal
      (emacsvox-agent-shell-test--capture-events
        (call-interactively #'emacsvox-agent-shell-table-speak-context))
      '((icon item)
        (speak
         "Header row, column 2 of 3; table has 2 data rows."))))
    (search-forward "Engineer")
    (backward-char (length "Engineer"))
    (should
     (equal
      (emacsvox-agent-shell-test--capture-events
        (call-interactively #'emacsvox-agent-shell-table-speak-context))
      '((icon item)
        (speak "Data row 1 of 2, column 2 of 3."))))))

(ert-deftest emacsvox-agent-shell-table-context-handles-headerless-and-outside ()
  "Manual context should count headerless rows and reject non-table text."
  (emacsvox-agent-shell-test--with-rendered-table
      "| hello | world |\n| goodbye | moon |\n"
    (goto-char (point-min))
    (search-forward "world")
    (backward-char (length "world"))
    (should
     (equal
      (emacsvox-agent-shell-test--capture-events
        (call-interactively #'emacsvox-agent-shell-table-speak-context))
      '((icon item) (speak "Row 1 of 2, column 2 of 2."))))
    (goto-char (point-max))
    (insert "\noutside")
    (should-not
     (emacsvox-agent-shell-test--capture-events
       (should-error
        (call-interactively #'emacsvox-agent-shell-table-speak-context)
        :type 'user-error)))))

(ert-deftest emacsvox-agent-shell-table-entry-is-directional-in-both-views ()
  "Real item navigation should find embedded tables in both directions."
  (dolist (case
           `((agent-shell-next-item
              agent-shell-mode forward
              ((icon open-object)
               (speak "Table, 1 data row, 2 columns. A."))
              ,?A)
             (agent-shell-previous-item
              agent-shell-mode backward
              ((icon open-object)
               (speak "Table, 1 data row, 2 columns. 2, B."))
              ,?2)
             (agent-shell-viewport-next-item
              agent-shell-viewport-view-mode forward
              ((icon open-object)
               (speak "Table, 1 data row, 2 columns. A."))
              ,?A)
             (agent-shell-viewport-previous-item
              agent-shell-viewport-view-mode backward
              ((icon open-object)
               (speak "Table, 1 data row, 2 columns. 2, B."))
              ,?2)))
    (should
     (equal
      (emacsvox-agent-shell-test--table-entry
       (nth 0 case) (nth 1 case) (nth 2 case))
      (list (nth 3 case) (nth 4 case))))))

(ert-deftest emacsvox-agent-shell-prompt-letters-do-not-discover-tables ()
  "Typing n or p at the live prompt should insert without moving focus."
  (dolist (key '("n" "p"))
    (let ((buffer (generate-new-buffer " *agent-shell-prompt-table-test*")))
      (unwind-protect
          (save-window-excursion
            (switch-to-buffer buffer)
            (insert "before\n| A |\n|---|\n| 1 |\nafter\n\nCodex> ")
            (agent-shell-markdown-replace-markup)
            (setq major-mode 'agent-shell-mode)
            (use-local-map agent-shell-mode-map)
            (goto-char (point-max))
            (setq-local comint-last-prompt
                        (cons (copy-marker (- (point) 7))
                              (copy-marker (point))))
            (let ((origin (point))
                  events)
              (cl-letf
                  (((symbol-function 'shell-maker-busy) (lambda () nil))
                   ((symbol-function 'shell-maker-point-at-last-prompt-p)
                    (lambda () t)))
                (setq events
                      (emacsvox-agent-shell-test--capture-events
                        (execute-kbd-macro (kbd key)))))
              (should (= (point) (point-max) (1+ origin)))
              (should (string-suffix-p (concat "Codex> " key)
                                       (buffer-string)))
              (should-not
               (get-text-property
                (point) 'agent-shell-markdown-table-source))
              (should-not
               (seq-some
                (lambda (event)
                  (and (eq (car event) 'speak)
                       (string-match-p
                        "Table"
                        (substring-no-properties (cadr event)))))
                events))))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))

(ert-deftest emacsvox-agent-shell-table-discovery-selects-nearest-visible ()
  "Discovery should visit multiple tables in order and ignore hidden tables."
  (emacsvox-agent-shell-test--with-rendered-table
      (concat "before\n| A |\n|---|\n| 1 |\nbetween\n"
              "| B |\n|---|\n| 2 |\nafter\n")
    (let* ((first
            (next-single-property-change
             (point-min) 'agent-shell-markdown-table-source nil (point-max)))
           (first-region
            (progn
              (goto-char first)
              (emacsvox-agent-shell--markdown-table-region-at-point)))
           (second
            (next-single-property-change
             (cdr first-region)
             'agent-shell-markdown-table-source nil (point-max))))
      (should
       (= first
          (emacsvox-agent-shell--table-between
           (point-min) (point-max) 'forward)))
      (should
       (equal
        (get-text-property
         (emacsvox-agent-shell--table-between
          (point-max) (point-min) 'backward)
         'agent-shell-markdown-table-source)
        "| B |\n|---|\n| 2 |"))
      (put-text-property (car first-region) (cdr first-region) 'invisible t)
      (should
       (= second
          (emacsvox-agent-shell--table-between
           (point-min) (point-max) 'forward))))))

(ert-deftest emacsvox-agent-shell-table-sequential-boundaries-exit ()
  "Sequential table commands should leave at either edge in both views."
  (dolist (case
           '((agent-shell-next-item agent-shell-mode "2"
              ((icon close-object) (speak "After table. after")) "after")
             (agent-shell-previous-item agent-shell-mode "A"
              ((icon close-object) (speak "Before table. before")) "before")
             (agent-shell-viewport-next-item
              agent-shell-viewport-view-mode "2"
              ((icon close-object) (speak "After table. after")) "after")
             (agent-shell-viewport-previous-item
              agent-shell-viewport-view-mode "A"
              ((icon close-object) (speak "Before table. before")) "before")))
    (emacsvox-agent-shell-test--with-rendered-table
        "before\n| A | B |\n|---|---|\n| 1 | 2 |\nafter\n"
      (goto-char (point-min))
      (search-forward (nth 2 case))
      (backward-char (length (nth 2 case)))
      (setq major-mode (nth 1 case))
      (cl-letf (((symbol-function 'shell-maker-busy) (lambda () t)))
        (should
         (equal
          (emacsvox-agent-shell-test--capture-events
            (call-interactively (nth 0 case)))
          (nth 3 case))))
      (should (looking-at (nth 4 case)))
      (should-not
       (get-text-property (point) 'agent-shell-markdown-table-source)))))

(ert-deftest emacsvox-agent-shell-table-row-speech-respects-title-settings ()
  "Logical row speech should announce a row title once and format each cell."
  (emacsvox-agent-shell-test--with-rendered-table
      (concat "| Name | Role | Notes |\n"
              "|---|---|---|\n"
              "| Alice | Engineer | Builds |\n"
              "| Bob | Reviewer | Checks |\n")
    (goto-char (point-min))
    (search-forward "Engineer")
    (backward-char (length "Engineer"))
    (dolist (case
             '(((column row) first
                "Alice. Engineer, Role. Builds, Notes.")
               ((column row) last
                "Alice. Role, Engineer. Notes, Builds.")
               ((column) first
                "Alice, Name. Engineer, Role. Builds, Notes.")
               (nil first "Alice. Engineer. Builds.")))
      (let ((emacsvox-agent-shell-table-titles (nth 0 case))
            (emacsvox-agent-shell-table-data-position (nth 1 case)))
        (should
         (equal
          (emacsvox-agent-shell-test--capture-events
            (call-interactively #'emacsvox-agent-shell-table-speak-row))
          `((icon item) (speak ,(nth 2 case)))))))))

(ert-deftest emacsvox-agent-shell-table-column-speech-respects-title-settings ()
  "Logical column speech should announce its title once and format each row."
  (emacsvox-agent-shell-test--with-rendered-table
      (concat "| Name | Role | Notes |\n"
              "|---|---|---|\n"
              "| Alice | Engineer | Builds |\n"
              "| Bob | Reviewer | Checks |\n")
    (goto-char (point-min))
    (search-forward "Engineer")
    (backward-char (length "Engineer"))
    (dolist (case
             '(((column row) first
                "Role. Engineer, Alice. Reviewer, Bob.")
               ((column row) last
                "Role. Alice, Engineer. Bob, Reviewer.")
               ((column) first "Role. Engineer. Reviewer.")
               ((row) first "Engineer, Alice. Reviewer, Bob.")
               (nil first "Engineer. Reviewer.")))
      (let ((emacsvox-agent-shell-table-titles (nth 0 case))
            (emacsvox-agent-shell-table-data-position (nth 1 case)))
        (should
         (equal
          (emacsvox-agent-shell-test--capture-events
            (call-interactively #'emacsvox-agent-shell-table-speak-column))
          `((icon item) (speak ,(nth 2 case)))))))))

(ert-deftest emacsvox-agent-shell-table-row-column-handle-table-kinds ()
  "Row and column speech should handle header rows and headerless tables."
  (let ((emacsvox-agent-shell-table-titles '(column row))
        (emacsvox-agent-shell-table-data-position 'first))
    (emacsvox-agent-shell-test--with-rendered-table
        "| Name | Role | Notes |\n|---|---|---|\n| Alice | Engineer | Builds |\n"
      (goto-char (point-min))
      (search-forward "Role")
      (backward-char (length "Role"))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (call-interactively #'emacsvox-agent-shell-table-speak-row))
        '((icon item) (speak "Header row. Name. Role. Notes.")))))
    (emacsvox-agent-shell-test--with-rendered-table
        "| hello | world |\n| goodbye | moon |\n"
      (goto-char (point-min))
      (search-forward "world")
      (backward-char (length "world"))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (call-interactively #'emacsvox-agent-shell-table-speak-row))
        '((icon item) (speak "hello. world."))))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (call-interactively #'emacsvox-agent-shell-table-speak-column))
        '((icon item)
          (speak "world, hello. moon, goodbye.")))))))

(ert-deftest emacsvox-agent-shell-table-row-column-reject-outside-table ()
  "Manual row and column commands should remain silent outside tables."
  (with-temp-buffer
    (insert "outside")
    (dolist (command '(emacsvox-agent-shell-table-speak-row
                       emacsvox-agent-shell-table-speak-column))
      (should-not
       (emacsvox-agent-shell-test--capture-events
         (should-error (call-interactively command) :type 'user-error))))))

(ert-deftest emacsvox-agent-shell-table-copy-cell-copies-logical-value ()
  "Cell copying should omit visual structure and text properties."
  (let ((kill-ring nil)
        (kill-ring-yank-pointer nil))
    (emacsvox-agent-shell-test--with-rendered-table
        "| Name | Value |\n|---|---|\n| Alice | `a|b` and x\\|y |\n"
      (goto-char (point-min))
      (search-forward "Alice")
      (agent-shell-markdown-table-next-cell)
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (call-interactively #'emacsvox-agent-shell-table-copy-cell))
        '((icon save-object) (speak "Copied table cell."))))
      (should (equal (car kill-ring) "a|b and x|y"))
      (should-not (text-properties-at 0 (car kill-ring))))))

(ert-deftest emacsvox-agent-shell-table-copy-cell-handles-blank-and-outside ()
  "Cell copying should preserve blanks and remain silent outside tables."
  (let ((kill-ring '("existing"))
        (kill-ring-yank-pointer nil))
    (emacsvox-agent-shell-test--with-rendered-table
        "| Name | Value |\n|---|---|\n| Alice |  |\n"
      (goto-char (point-min))
      (search-forward "Alice")
      (agent-shell-markdown-table-next-cell)
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (call-interactively #'emacsvox-agent-shell-table-copy-cell))
        '((icon save-object) (speak "Copied table cell."))))
      (should (equal (car kill-ring) "")))
    (with-temp-buffer
      (insert "outside")
      (should-not
       (emacsvox-agent-shell-test--capture-events
         (should-error
          (call-interactively #'emacsvox-agent-shell-table-copy-cell)
          :type 'user-error)))
      (should (equal (car kill-ring) "")))))

(ert-deftest emacsvox-agent-shell-table-copy-row-and-column-are-plain ()
  "Row and column copying should use tabular plain-text separators."
  (let ((kill-ring nil)
        (kill-ring-yank-pointer nil))
    (emacsvox-agent-shell-test--with-rendered-table
        "| Name | Value |\n|---|---|\n| Alice | `a|b` |\n| Bob | two |\n"
      (goto-char (point-min))
      (search-forward "a|b")
      (backward-char (length "a|b"))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (call-interactively #'emacsvox-agent-shell-table-copy-row))
        '((icon save-object) (speak "Copied table row."))))
      (should (equal (car kill-ring) "Alice\ta|b"))
      (should-not (text-properties-at 0 (car kill-ring)))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (call-interactively #'emacsvox-agent-shell-table-copy-column))
        '((icon save-object) (speak "Copied table column."))))
      (should (equal (car kill-ring) "Value\na|b\ntwo"))
      (should-not (text-properties-at 0 (car kill-ring))))
    (with-temp-buffer
      (insert "outside")
      (dolist (command '(emacsvox-agent-shell-table-copy-row
                         emacsvox-agent-shell-table-copy-column))
        (should-error (call-interactively command) :type 'user-error))
      (should (equal (car kill-ring) "Value\na|b\ntwo")))))

(ert-deftest emacsvox-agent-shell-table-grid-navigation-is-logical ()
  "Grid movement should retain row/column identity across visual wrapping."
  (let ((emacsvox-agent-shell-table-titles '(column row))
        (emacsvox-agent-shell-table-data-position 'first)
        (agent-shell-markdown-table-max-width-fraction 1.0))
    (cl-letf (((symbol-function 'agent-shell-markdown--display-width)
               (lambda (&optional _window) 38)))
      (emacsvox-agent-shell-test--with-rendered-table
          (concat "| Name | Role | Notes |\n"
                  "|---|---|---|\n"
                  "| Alice | Engineer | owns a long wrapped description |\n"
                  "| Bob | Reviewer | Checks |\n")
        (goto-char (point-min))
        (search-forward "Engineer")
        (backward-char (length "Engineer"))
        (should
         (equal
          (emacsvox-agent-shell-test--capture-events
            (call-interactively
             #'emacsvox-agent-shell-table-next-column))
          '((icon item)
            (speak
             "owns a long wrapped description, Alice, Notes."))))
        (should
         (equal
          (emacsvox-agent-shell-test--capture-events
            (call-interactively #'emacsvox-agent-shell-table-next-row))
          '((icon item) (speak "Bob. Reviewer, Role. Checks, Notes."))))
        (should
         (equal
          (emacsvox-agent-shell-test--capture-events
            (call-interactively
             #'emacsvox-agent-shell-table-previous-column))
          '((icon item) (speak "Reviewer, Bob, Role."))))
        (should
         (equal
          (emacsvox-agent-shell-test--capture-events
            (call-interactively #'emacsvox-agent-shell-table-previous-row))
          '((icon item)
            (speak "Alice. Engineer, Role. owns a long wrapped description, Notes."))))))))

(ert-deftest emacsvox-agent-shell-table-grid-navigation-accepts-leading-border ()
  "Grid movement should accept ordinary line entry on the leading border."
  (let ((emacsvox-agent-shell-table-titles '(column))
        (emacsvox-agent-shell-table-data-position 'first))
    (emacsvox-agent-shell-test--with-rendered-table
        "before\n| A | B |\n|---|---|\n| 1 | 2 |\nafter\n"
      (goto-char (point-min))
      (goto-char
       (next-single-property-change
        (point) 'agent-shell-markdown-table-source nil (point-max)))
      (should
       (get-text-property (point) 'agent-shell-markdown-table-source))
      (should-not
       (get-text-property (point) 'agent-shell-markdown-table-cell-start))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (call-interactively #'emacsvox-agent-shell-table-next-row))
        '((icon item) (speak "1, A. 2, B.")))))))

(ert-deftest emacsvox-agent-shell-table-grid-navigation-accepts-bottom-entry ()
  "Grid movement should accept upward entry on the final row's border."
  (let ((emacsvox-agent-shell-table-titles '(column))
        (emacsvox-agent-shell-table-data-position 'first))
    (emacsvox-agent-shell-test--with-rendered-table
        "before\n| A | B |\n|---|---|\n| 1 | 2 |\nafter\n"
      (goto-char (point-min))
      (goto-char
       (next-single-property-change
        (point) 'agent-shell-markdown-table-source nil (point-max)))
      (let ((region (emacsvox-agent-shell--markdown-table-region-at-point)))
        (goto-char (1- (cdr region)))
        (beginning-of-line))
      (should
       (get-text-property (point) 'agent-shell-markdown-table-source))
      (should-not
       (get-text-property (point) 'agent-shell-markdown-table-cell-start))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (call-interactively #'emacsvox-agent-shell-table-previous-row))
        '((icon item) (speak "Header row. A. B.")))))))

(ert-deftest emacsvox-agent-shell-table-grid-navigation-handles-edges ()
  "Horizontal edges should warn; vertical edges should leave the table."
  (let ((emacsvox-agent-shell-table-titles '(column))
        (emacsvox-agent-shell-table-data-position 'first))
    (emacsvox-agent-shell-test--with-rendered-table
        "before\n| A | B |\n|---|---|\n| 1 | 2 |\nafter\n"
      (goto-char (point-min))
      (search-forward "A")
      (backward-char)
      (let ((position (point)))
        (should
         (equal
          (emacsvox-agent-shell-test--capture-events
            (call-interactively
             #'emacsvox-agent-shell-table-previous-column))
          '((icon warn-user) (speak "Left edge of table."))))
        (should (= position (point))))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (call-interactively #'emacsvox-agent-shell-table-previous-row))
        '((icon close-object) (speak "Before table. before"))))
      (should (looking-at "before"))
      (search-forward "2")
      (backward-char)
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (call-interactively #'emacsvox-agent-shell-table-next-row))
        '((icon close-object) (speak "After table. after"))))
      (should (looking-at "after")))))

(ert-deftest emacsvox-agent-shell-table-explicit-exit-moves-past-table ()
  "Meta arrow commands should leave directly in either direction."
  (emacsvox-agent-shell-test--with-rendered-table
      "before\n| A | B |\n|---|---|\n| 1 | 2 |\nafter\n"
    (goto-char (point-min))
    (search-forward "1")
    (backward-char)
    (should
     (equal
      (emacsvox-agent-shell-test--capture-events
        (call-interactively #'emacsvox-agent-shell-table-exit-forward))
      '((icon close-object) (speak "After table. after"))))
    (search-backward "B")
    (should
     (equal
      (emacsvox-agent-shell-test--capture-events
        (call-interactively #'emacsvox-agent-shell-table-exit-backward))
      '((icon close-object) (speak "Before table. before"))))))

(ert-deftest emacsvox-agent-shell-table-navigation-is-contextual ()
  "Ordinary cursor entry should announce and activate table-only keys."
  (let ((emacsvox-agent-shell-table-titles '(column row))
        (emacsvox-agent-shell-table-data-position 'first))
    (emacsvox-agent-shell-test--with-rendered-table
        "before\n| Name | Role |\n|---|---|\n| Alice | Engineer |\nafter\n"
      (goto-char (point-min))
      (setq-local emacsvox-aural-module 'viewport)
      (emacsvox-agent-shell--table-navigation-setup)
      (should (eq emacsvox-aural-module 'agent-shell))
      (should-not emacsvox-agent-shell--table-navigation-active)
      (emacsvox-agent-shell--table-navigation-pre-command)
      (search-forward "Engineer")
      (backward-char (length "Engineer"))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (emacsvox-agent-shell--table-navigation-post-command))
        '((icon open-object)
          (speak
           "Table, 1 data row, 2 columns. Engineer, Alice, Role."))))
      (should emacsvox-agent-shell--table-navigation-active)
      (should
       (eq (key-binding (kbd "C-M-<right>"))
           #'emacsvox-agent-shell-table-next-column))
      (dolist
          (binding
           `(("<left>" . left-char)
             ("<right>" . right-char)
             ("C-M-<left>" . ,#'emacsvox-agent-shell-table-previous-column)
             ("r" . ,#'emacsvox-agent-shell-table-speak-row)
             ("c" . ,#'emacsvox-agent-shell-table-speak-column)
             ("SPC" . ,#'emacsvox-agent-shell-table-speak-cell)
             ("." . ,#'emacsvox-agent-shell-table-speak-context)
             ("=" . ,#'emacsvox-agent-shell-table-speak-dimensions)
             ("w" . ,#'emacsvox-agent-shell-table-copy-cell)
             ("k k" . ,#'emacsvox-agent-shell-table-copy-cell)
             ("k r" . ,#'emacsvox-agent-shell-table-copy-row)
             ("k c" . ,#'emacsvox-agent-shell-table-copy-column)
             ("a" . ,#'emacsvox-table-settings)
             ("M-<up>" . ,#'emacsvox-agent-shell-table-exit-backward)
             ("M-<down>" . ,#'emacsvox-agent-shell-table-exit-forward)))
        (should
         (eq (lookup-key emacsvox-agent-shell--table-navigation-map
                         (kbd (car binding)))
             (cdr binding))))
      (goto-char (point-max))
      (emacsvox-agent-shell--table-navigation-post-command)
      (should-not emacsvox-agent-shell--table-navigation-active)
      (emacsvox-agent-shell--table-navigation-cleanup)
      (should (eq emacsvox-aural-module 'viewport))
      (should-not
       (memq #'emacsvox-agent-shell--table-navigation-post-command
             post-command-hook)))))

(ert-deftest emacsvox-agent-shell-table-arrows-separate-characters-and-columns ()
  "Arrow keystrokes read characters; Control-Meta arrows traverse table cells."
  (dolist (mode '(agent-shell-mode agent-shell-viewport-view-mode))
    (save-window-excursion
      (emacsvox-agent-shell-test--with-rendered-table
          "before\n| Name | Role |\n|---|---|\n| Alice | Engineer |\nafter\n"
        (switch-to-buffer (current-buffer))
        (setq major-mode mode)
        (use-local-map (if (eq mode 'agent-shell-mode) agent-shell-mode-map
                         agent-shell-viewport-view-mode-map))
        (emacsvox-agent-shell--table-navigation-setup)
        (goto-char (point-min))
        (search-forward "Alice")
        (backward-char (length "Alice"))
        (emacsvox-agent-shell-test--capture-events
          (emacsvox-agent-shell--table-navigation-post-command))
        (let ((origin (point)))
          (emacsvox-agent-shell-test--capture-events
            (execute-kbd-macro (kbd "<right>")))
          (should (= (point) (1+ origin)))
          (emacsvox-agent-shell-test--capture-events
            (execute-kbd-macro (kbd "<left>")))
          (should (= (point) origin))
          (let ((events (emacsvox-agent-shell-test--capture-events
                          (execute-kbd-macro (kbd "C-M-<right>")))))
            (should (looking-at "Engineer"))
            (should (seq-some (lambda (event)
                                (and (eq (car event) 'speak)
                                     (string-match-p "Engineer" (cadr event))))
                              events)))
          (emacsvox-agent-shell-test--capture-events
            (execute-kbd-macro (kbd "C-M-<left>")))
          (should (= (point) origin))
          (should (looking-at "Alice"))
          (dolist (case '(("C-M-<right>" "Engineer")
                          ("C-M-<up>" "Role")
                          ("C-M-<down>" "Engineer")
                          ("C-M-<down>" "Engineer")
                          ("<down>" "after")))
            (emacsvox-agent-shell-test--capture-events
              (execute-kbd-macro (kbd (car case))))
            (should (looking-at (cadr case))))
          (should-not emacsvox-agent-shell--table-navigation-active))
        (emacsvox-agent-shell--table-navigation-cleanup)))))

(ert-deftest emacsvox-agent-shell-table-vertical-arrows-stop-at-edges ()
  "Cell arrows stop at either edge.  Plain arrows and line motion can leave."
  (dolist (mode '(agent-shell-mode agent-shell-viewport-view-mode))
    (dolist (case '(("C-M-<up>" "Name" "First row of table." "<up>" "before")
                    ("C-M-<down>" "Alice" "Last row of table." "<down>" "after")
                    ("C-M-<up>" "Name" "First row of table." "C-p" "before")
                    ("C-M-<down>" "Alice" "Last row of table." "C-n" "after")))
      (save-window-excursion
        (emacsvox-agent-shell-test--with-rendered-table
            "(before)\n| Name | Role |\n|---|---|\n| Alice | Engineer |\n(after)\n"
          (switch-to-buffer (current-buffer))
          (setq major-mode mode)
          (use-local-map (if (eq mode 'agent-shell-mode) agent-shell-mode-map
                          agent-shell-viewport-view-mode-map))
          (emacsvox-agent-shell--table-navigation-setup)
          (goto-char (point-min))
          (search-forward (nth 1 case))
          (backward-char (length (nth 1 case)))
          (emacsvox-agent-shell-test--capture-events
            (emacsvox-agent-shell--table-navigation-post-command))
          (let ((origin (point)))
            (dotimes (_ 2)
              (should (member (list 'speak (nth 2 case))
                              (emacsvox-agent-shell-test--capture-events
                                (execute-kbd-macro (kbd (car case))))))
              (should (= (point) origin))
              (should emacsvox-agent-shell--table-navigation-active))
            (emacsvox-agent-shell-test--capture-events (execute-kbd-macro (kbd "q")))
            (should-not emacsvox-agent-shell--table-navigation-active)
            (should (member (list 'speak (concat "Table reading. " (nth 2 case)))
                            (emacsvox-agent-shell-test--capture-events
                              (execute-kbd-macro (kbd (car case))))))
            (should (= (point) origin))
            (should emacsvox-agent-shell--table-navigation-active))
          ;; Ordinary line motion can cross borders and blank lines on the way out.
          (let ((emacsvox-table-reader-movement-speech 'cell))
            (if (member (nth 3 case) '("C-p" "C-n"))
                (cl-loop repeat 6
                         until (save-excursion
                                 (beginning-of-line)
                                 (looking-at-p (regexp-quote (concat "(" (nth 4 case) ")"))))
                         do (emacsvox-agent-shell-test--capture-events
                              (execute-kbd-macro (kbd (nth 3 case)))))
                (emacsvox-agent-shell-test--capture-events
                  (execute-kbd-macro (kbd (nth 3 case))))))
          (should-not emacsvox-agent-shell--table-navigation-active)
          (should (string-match-p (nth 4 case)
                                  (buffer-substring-no-properties
                                   (line-beginning-position) (line-end-position))))
          (let ((origin (point)))
            (emacsvox-agent-shell-test--capture-events
              (execute-kbd-macro (kbd (car case))))
            (should (= (point) origin)))
          (emacsvox-agent-shell--table-navigation-cleanup))))))

(defun emacsvox-agent-shell-test--wrapped-cell-motion ()
  "Check complete cell traversal with real rendering in the current frame."
  (dolist (mode '(agent-shell-mode agent-shell-viewport-view-mode))
    (dolist (unicode '(nil t))
      (let* ((agent-shell-markdown-table-use-unicode-borders unicode)
             (left "alpha beta gamma delta")
             (right "ONE TWO THREE FOUR FIVE")
             (source (format "| Left | Right |\n|---|---|\n| %s | %s |\n| end |  |" left right)))
        (save-window-excursion
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            ;; Fixed column budgets exercise actual upstream wrapping, including
            ;; in batch runs; the graphical gate also visits this helper.
            (insert
             (propertize
              (concat
               (agent-shell-markdown--render-table-data-row
                :processed-cells '("Left" "Right") :col-widths '(8 8))
               "\n"
               (agent-shell-markdown--render-table-data-row
                :processed-cells (list left right) :col-widths '(8 8))
               "\n"
               (agent-shell-markdown--render-table-data-row
                :processed-cells '("end" "") :col-widths '(8 8)))
              'agent-shell-markdown-table-source source))
            (setq major-mode mode)
            (use-local-map (if (eq mode 'agent-shell-mode) agent-shell-mode-map
                            agent-shell-viewport-view-mode-map))
            (emacsvox-agent-shell--table-navigation-setup)
            (goto-char (point-min))
            (search-forward "alpha")
            (backward-char 5)
            (emacsvox-agent-shell-test--capture-events
              (emacsvox-agent-shell--table-navigation-post-command))
            (when (display-graphic-p) (redisplay t))
            (let ((origin (point)))
              (dolist (keys '(("<right>" "<left>") ("C-f" "C-b")))
                (goto-char origin)
                (dotimes (index (length left))
                  (should (= (char-after) (aref left index)))
                  (let ((cell (emacsvox-agent-shell--markdown-table-cell-at-point)))
                    (should (= (plist-get cell :row-index) 1))
                    (should (= (plist-get cell :column-index) 0)))
                  (emacsvox-agent-shell-test--capture-events
                    (execute-kbd-macro (kbd (car keys)))))
                (let ((end (point)))
                  (emacsvox-agent-shell-test--capture-events
                    (execute-kbd-macro (kbd (car keys))))
                  (should (= (point) end)))
                (dotimes (index (length left))
                  (emacsvox-agent-shell-test--capture-events
                    (execute-kbd-macro (kbd (cadr keys))))
                  (should (= (char-after) (aref left (- (length left) index 1)))))
                (should (= (point) origin)))
              (dolist (keys '(("M-f" "M-b") ("C-<right>" "C-<left>")))
                (goto-char origin)
                (dolist (word '("beta" "gamma" "delta"))
                  (let ((events
                         (emacsvox-agent-shell-test--capture-events
                           (execute-kbd-macro (kbd (car keys))))))
                    (should (looking-at word))
                    (should (equal (seq-filter (lambda (e) (eq (car e) 'speak)) events)
                                   (list (list 'speak word))))))
                (dolist (word '("gamma" "beta" "alpha"))
                  (emacsvox-agent-shell-test--capture-events
                    (execute-kbd-macro (kbd (cadr keys))))
                  (should (looking-at word))))
              ;; Counts and negative arguments stay in logical cell order.
              (emacsvox-agent-shell-test--capture-events
                (execute-kbd-macro (kbd "C-u 11 <right>")))
              (should (looking-at "gamma"))
              (emacsvox-agent-shell-test--capture-events
                (execute-kbd-macro (kbd "C-u -11 <right>")))
              (should (= (point) origin))
              ;; Plain movement still leaves column and row commands usable.
              (emacsvox-agent-shell-test--capture-events
                (execute-kbd-macro (kbd "M-f"))
                (execute-kbd-macro (kbd "C-M-<right>")))
              (should (looking-at "ONE"))
              (dotimes (index (length right))
                (should (= (char-after) (aref right index)))
                (emacsvox-agent-shell-test--capture-events
                  (execute-kbd-macro (kbd "<right>"))))
              (emacsvox-agent-shell-test--capture-events
                (execute-kbd-macro (kbd "<down>")))
              (let ((blank (point)))
                (emacsvox-agent-shell-test--capture-events
                  (execute-kbd-macro (kbd "<right>"))
                  (execute-kbd-macro (kbd "M-f")))
                (should (= (point) blank))))))))))

(ert-deftest emacsvox-agent-shell-wrapped-cell-character-and-word-motion ()
  "Character and word keys traverse both columns without crossing cells."
  (emacsvox-agent-shell-test--wrapped-cell-motion))

(ert-deftest emacsvox-agent-shell-wrapped-cell-hard-word-break ()
  "A word split across physical lines is spoken and traversed as one word."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((text "go antidisestablishmentarianism end"))
        (insert (propertize
                 (agent-shell-markdown--render-table-data-row
                  :processed-cells (list text "other column") :col-widths '(8 8))
                 'agent-shell-markdown-table-source
                 (format "| %s | other column |" text)))
        (setq major-mode 'agent-shell-mode)
        (use-local-map agent-shell-mode-map)
        (emacsvox-agent-shell--table-navigation-setup)
        (goto-char (point-min))
        (search-forward "go")
        (backward-char 2)
        (emacsvox-agent-shell-test--capture-events
          (emacsvox-agent-shell--table-navigation-post-command))
        (let ((origin (point)))
          (let ((events (emacsvox-agent-shell-test--capture-events
                          (execute-kbd-macro (kbd "M-f")))))
            (should (member '(speak "antidisestablishmentarianism") events)))
          (emacsvox-agent-shell-test--capture-events
            (execute-kbd-macro (kbd "M-f")))
          (should (looking-at "end"))
          (goto-char origin)
          (dotimes (index (length text))
            (should (= (char-after) (aref text index)))
            (emacsvox-agent-shell-test--capture-events
              (execute-kbd-macro (kbd "<right>")))))))))

(ert-deftest emacsvox-agent-shell-table-arrows-distinguish-cell-and-row-speech ()
  "Modified arrows read cells; plain arrows read rows in the same column."
  (let ((emacsvox-agent-shell-table-titles '(column row))
        (emacsvox-agent-shell-table-data-position 'first)
        (agent-shell-markdown-table-max-width-fraction 0.4)
        (notes (string-join (make-list 12 "long note") " ")))
    (dolist (mode '(agent-shell-mode agent-shell-viewport-view-mode))
      (save-window-excursion
        (emacsvox-agent-shell-test--with-rendered-table
            (concat "before\n| Name | Role | Notes |\n|---|---|---|\n"
                    "| Alice | Engineer | " notes " |\n"
                    "| Bob | Reviewer |  |\nafter\n")
          (switch-to-buffer (current-buffer))
          (setq major-mode mode)
          (use-local-map (if (eq mode 'agent-shell-mode) agent-shell-mode-map
                           agent-shell-viewport-view-mode-map))
          (emacsvox-agent-shell--table-navigation-setup)
          (goto-char (point-min))
          (search-forward "Engineer")
          (backward-char (length "Engineer"))
          (emacsvox-agent-shell-test--capture-events
            (emacsvox-agent-shell--table-navigation-post-command))
          (dolist (case `(("<down>" "Reviewer" "Bob. Reviewer, Role. blank, Notes.")
                          ("<up>" "Engineer" ,(concat "Alice. Engineer, Role. " notes ", Notes."))
                          ("C-M-<up>" "Role" "Role.")
                          ("C-u 2 C-M-<down>" "Reviewer" "Reviewer, Bob, Role.")
                          ("C-u -1 C-M-<down>" "Engineer" "Engineer, Alice, Role.")
                          ("C-u 9 C-M-<down>" "Reviewer" "Reviewer, Bob, Role.")
                          ("C-u 9 C-M-<up>" "Role" "Role.")
                          ("C-M-<down>" "Engineer" "Engineer, Alice, Role.")
                          ("C-M-<up>" "Role" "Role.")
                          ("C-M-<down>" "Engineer" "Engineer, Alice, Role.")))
            (let ((events (emacsvox-agent-shell-test--capture-events
                            (execute-kbd-macro (kbd (car case))))))
              (should (looking-at (nth 1 case)))
              (should (= 1 (plist-get
                            (emacsvox-agent-shell--markdown-table-cell-at-point)
                            :column-index)))
              (should (equal (seq-filter (lambda (event) (eq (car event) 'speak)) events)
                             (list (list 'speak (nth 2 case)))))))
          (emacsvox-agent-shell-test--capture-events
            (execute-kbd-macro (kbd "C-M-<right>")))
          (dolist (case `(("C-M-<down>" "" "blank, Bob, Notes.")
                          ("C-M-<up>" ,notes ,(concat notes ", Alice, Notes."))))
            (let ((events (emacsvox-agent-shell-test--capture-events
                            (execute-kbd-macro (kbd (car case))))))
              (should (equal (plist-get
                              (emacsvox-agent-shell--markdown-table-cell-at-point)
                              :data)
                             (nth 1 case)))
              (should (equal (seq-filter (lambda (event) (eq (car event) 'speak)) events)
                             (list (list 'speak (nth 2 case)))))))
          (emacsvox-agent-shell--table-navigation-cleanup))))))

(ert-deftest emacsvox-agent-shell-table-feedback-handles-title-cells-and-blanks ()
  "Table feedback should avoid duplicate titles and name blank data."
  (let ((emacsvox-agent-shell-table-titles '(column row))
        (emacsvox-agent-shell-table-data-position 'first))
    (emacsvox-agent-shell-test--with-rendered-table
        "| Name | Role |\n|---|---|\n| Alice |  |\n"
      (goto-char (point-min))
      (search-forward "Role")
      (backward-char (length "Role"))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (emacsvox-agent-shell--table-cell-feedback))
        '((icon item) (speak "Role."))))
      (search-forward "Alice")
      (backward-char (length "Alice"))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (emacsvox-agent-shell--table-cell-feedback))
        '((icon item) (speak "Alice, Name."))))
      (agent-shell-markdown-table-next-cell)
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (emacsvox-agent-shell--table-cell-feedback))
        '((icon item) (speak "blank, Alice, Role.")))))))

(ert-deftest emacsvox-agent-shell-table-feedback-preserves-logical-cells ()
  "Table feedback should speak wrapped cells and protected pipes in full."
  (let ((emacsvox-agent-shell-table-titles '(column row))
        (emacsvox-agent-shell-table-data-position 'first)
        (agent-shell-markdown-table-max-width-fraction 1.0))
    (cl-letf (((symbol-function 'agent-shell-markdown--display-width)
               (lambda (&optional _window) 35)))
      (emacsvox-agent-shell-test--with-rendered-table
          (concat "| Code | Notes |\n"
                  "|---|---|\n"
                  "| `a|b` | owns a long wrapped description |\n")
        (goto-char (point-min))
        (search-forward "owns a long")
        (backward-char (length "owns a long"))
        (should
         (equal
          (emacsvox-agent-shell-test--capture-events
            (emacsvox-agent-shell--table-cell-feedback))
          '((icon item)
            (speak
             "owns a long wrapped description, a|b, Notes."))))))))

(ert-deftest emacsvox-agent-shell-table-feedback-respects-headerless-tables ()
  "A table without a separator should not invent column titles."
  (let ((emacsvox-agent-shell-table-titles '(column row))
        (emacsvox-agent-shell-table-data-position 'first))
    (emacsvox-agent-shell-test--with-rendered-table
        "| hello | world |\n| goodbye | moon |\n"
      (goto-char (point-min))
      (search-forward "world")
      (backward-char (length "world"))
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (emacsvox-agent-shell--table-cell-feedback))
        '((icon item) (speak "world, hello.")))))))

(ert-deftest emacsvox-agent-shell-table-navigation-speaks-in-both-views ()
  "Shell and viewport table traversal should share semantic feedback."
  (let ((emacsvox-agent-shell-table-titles '(column))
        (emacsvox-agent-shell-table-data-position 'first))
    (emacsvox-agent-shell-test--with-rendered-table
        "before\n| A | B |\n|---|---|\n| 1 | 2 |\nafter\n"
      (goto-char (point-min))
      (goto-char
       (next-single-property-change
        (point) 'agent-shell-markdown-table-source nil (point-max)))
      (search-forward "B")
      (backward-char)
      (setq major-mode 'agent-shell-mode)
      (cl-letf (((symbol-function 'shell-maker-busy) (lambda () t)))
        (should
         (equal
          (emacsvox-agent-shell-test--capture-events
            (call-interactively #'agent-shell-next-item))
          '((icon item) (speak "1, A.")))))
      (search-forward "2")
      (backward-char)
      (setq major-mode 'agent-shell-viewport-view-mode)
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (call-interactively #'agent-shell-viewport-previous-item))
        '((icon item) (speak "1, A."))))
      (search-forward "2")
      (backward-char)
      (should
       (equal
        (emacsvox-agent-shell-test--capture-events
          (call-interactively #'agent-shell-viewport-next-item))
        '((icon close-object) (speak "After table. after")))))))

(ert-deftest emacsvox-agent-shell-unknown-block-uses-fallback ()
  "Unknown non-empty content should reach the fallback speaker."
  (should
   (equal
    (emacsvox-agent-shell-test--speak-pending
     '(("request-mystery" . "Unrecognized but useful content")))
    '((speak "Unrecognized but useful content")))))

(ert-deftest emacsvox-agent-shell-unknown-block-respects-speech-level ()
  "Unknown content should be discoverable without adding background chatter."
  (with-temp-buffer
    (setq-local emacsvox-agent-shell-speech-level 'response)
    (should
     (equal
      (emacsvox-agent-shell-test--capture-events
        (emacsvox-agent-shell--speak-content "Useful content" 'unknown))
      '((speak "Additional agent content available."))))
    (setq-local emacsvox-agent-shell-speech-level 'notify)
    (should-not
     (emacsvox-agent-shell-test--capture-events
       (emacsvox-agent-shell--speak-content "Useful content" 'unknown)))
    (setq-local emacsvox-agent-shell-speech-level 'quiet)
    (should-not
     (emacsvox-agent-shell-test--capture-events
       (emacsvox-agent-shell--speak-content "Useful content" 'unknown)))))

(ert-deftest emacsvox-agent-shell-advice-targets-exist ()
  "Every configured advice and public integration target should exist."
  (should-not
   (seq-remove (lambda (entry) (fboundp (car entry)))
               emacsvox-agent-shell--advice-list))
  (should (fboundp 'shell-maker-history))
  (should-not (assq 'agent-shell--update-fragment
                    emacsvox-agent-shell--advice-list)))

(ert-deftest emacsvox-agent-shell-viewport-submit-uses-public-status ()
  "Pre-send status predicts submission, but newer busy routes need observation."
  (let (status)
    (cl-letf (((symbol-function 'emacsvox-agent-shell--session-buffer)
               (lambda (&optional _) (current-buffer)))
              ((symbol-function 'agent-shell-status)
               (lambda (&rest arguments)
                 (should (eq (plist-get arguments :shell-buffer)
                             (current-buffer)))
                 status)))
      (dolist (case `((ready submitted)
                      (busy nil)
                      (blocked nil)
                      (unknown nil)))
        (setq status (car case))
        (should
         (eq (emacsvox-agent-shell--viewport-submit-disposition)
             (cadr case))))))
  (cl-letf (((symbol-function 'emacsvox-agent-shell--session-buffer)
             (lambda (&optional _) (user-error "No session"))))
    (should-not (emacsvox-agent-shell--viewport-submit-disposition)))
  (should
   (equal
    (emacsvox-agent-shell--viewport-submit-announcement nil t nil)
    "Prompt sent. Continue composing.")))

(ert-deftest emacsvox-agent-shell-viewport-submit-announces-success ()
  "A ready session should report immediate viewport submission."
  (let ((agent-shell-prefer-viewport-interaction t)
        (agent-shell-session-strategy 'new-deferred)
        sent)
    (with-temp-buffer
      (setq major-mode 'agent-shell-viewport-edit-mode)
      (cl-letf (((symbol-function
                  'agent-shell-viewport-compose-send-and-wait-for-response)
                 (lambda () (setq sent t)))
                ((symbol-function
                  'emacsvox-agent-shell--viewport-submit-disposition)
                 (lambda () 'submitted)))
        (should
         (equal
          (emacsvox-agent-shell-test--capture-events
            (call-interactively #'agent-shell-viewport-compose-send))
          '((icon close-object)
            (speak "Prompt submitted."))))
        (should sent)))))

(ert-deftest emacsvox-agent-shell-viewport-submit-announces-queueing ()
  "A busy session should report that its viewport prompt was queued."
  (let ((agent-shell-prefer-viewport-interaction t)
        (agent-shell-session-strategy 'new-deferred)
        sent)
    (with-temp-buffer
      (setq major-mode 'agent-shell-viewport-edit-mode)
      (cl-letf (((symbol-function
                  'agent-shell-viewport-compose-send-and-wait-for-response)
                 (lambda () (setq sent t)))
                ((symbol-function
                  'emacsvox-agent-shell--viewport-submit-disposition)
                 (lambda () 'queued)))
        (should
         (equal
          (emacsvox-agent-shell-test--capture-events
            (call-interactively #'agent-shell-viewport-compose-send))
          '((icon close-object)
            (speak "Prompt queued."))))
        (should sent)))))

(ert-deftest emacsvox-agent-shell-viewport-submit-announces-continued-compose ()
  "A prefix submission should say that composition remains available."
  (let ((agent-shell-session-strategy 'new-deferred)
        (agent-shell-viewport-dismiss-on-send t)
        queued)
    (with-temp-buffer
      (setq major-mode 'agent-shell-viewport-edit-mode)
      (cl-letf (((symbol-function 'agent-shell-viewport--compose-queue)
                 (lambda () (setq queued t)))
                ((symbol-function
                  'emacsvox-agent-shell--viewport-submit-disposition)
                 (lambda () 'queued)))
        (should
         (equal
          (emacsvox-agent-shell-test--capture-events
            (let ((current-prefix-arg '(4)))
              (call-interactively #'agent-shell-viewport-compose-send)))
          '((icon task-done)
            (speak "Prompt queued. Continue composing."))))
        (should queued)
        (should (eq major-mode 'agent-shell-viewport-edit-mode))))))

(ert-deftest emacsvox-agent-shell-viewport-submit-announces-dismissal ()
  "A fire-and-forget submission should report compose-window dismissal."
  (let ((agent-shell-session-strategy 'new-deferred)
        (agent-shell-viewport-dismiss-on-send t)
        dismissed)
    (with-temp-buffer
      (setq major-mode 'agent-shell-viewport-edit-mode)
      (cl-letf (((symbol-function
                  'agent-shell-viewport-compose-send-and-dismiss)
                 (lambda () (setq dismissed t)))
                ((symbol-function
                  'emacsvox-agent-shell--viewport-submit-disposition)
                 (lambda () 'submitted)))
        (should
         (equal
          (emacsvox-agent-shell-test--capture-events
            (call-interactively #'agent-shell-viewport-compose-send))
          '((icon close-object)
            (speak
             "Prompt submitted. Compose window dismissed."))))
        (should dismissed)))))

(ert-deftest emacsvox-agent-shell-viewport-submit-does-not-confirm-error ()
  "A failed viewport submission should not produce a success cue."
  (let ((agent-shell-prefer-viewport-interaction t)
        (agent-shell-session-strategy 'new-deferred))
    (with-temp-buffer
      (setq major-mode 'agent-shell-viewport-edit-mode)
      (cl-letf (((symbol-function
                  'agent-shell-viewport-compose-send-and-wait-for-response)
                 (lambda () (user-error "Nothing to send")))
                ((symbol-function
                  'emacsvox-agent-shell--viewport-submit-disposition)
                 (lambda () 'submitted)))
        (should-not
         (emacsvox-agent-shell-test--capture-events
           (should-error
            (call-interactively #'agent-shell-viewport-compose-send)
            :type 'user-error)))))))

(ert-deftest emacsvox-agent-shell-viewport-cancel-announces-accepted-only ()
  "Viewport cancellation should distinguish acceptance from declining it."
  (let ((shell-buffer (generate-new-buffer " *agent-shell-shell-test*"))
        (agent-shell-prefer-viewport-interaction t))
    (unwind-protect
        (with-temp-buffer
          (insert "draft prompt")
          (setq major-mode 'agent-shell-viewport-edit-mode)
          (cl-letf (((symbol-function 'agent-shell-viewport--ensure-buffer)
                     #'ignore)
                    ((symbol-function 'agent-shell-viewport--shell-buffer)
                     (lambda () shell-buffer))
                    ((symbol-function 'shell-maker-history-position)
                     (lambda () t))
                    ((symbol-function 'agent-shell-viewport-view-last)
                     (lambda ()
                       (setq major-mode 'agent-shell-viewport-view-mode)))
                    ((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
            (should
             (equal
              (emacsvox-agent-shell-test--capture-events
                (call-interactively #'agent-shell-viewport-compose-cancel))
              '((icon close-object)
                (speak "Prompt composition cancelled."))))
            (should (eq major-mode 'agent-shell-viewport-view-mode)))
          (setq major-mode 'agent-shell-viewport-edit-mode)
          (cl-letf (((symbol-function 'agent-shell-viewport--ensure-buffer)
                     #'ignore)
                    ((symbol-function 'agent-shell-viewport--shell-buffer)
                     (lambda () shell-buffer))
                    ((symbol-function 'shell-maker-history-position)
                     (lambda () t))
                    ((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
            (should-not
             (emacsvox-agent-shell-test--capture-events
               (call-interactively #'agent-shell-viewport-compose-cancel)))
            (should (eq major-mode 'agent-shell-viewport-edit-mode))))
      (when (buffer-live-p shell-buffer)
        (kill-buffer shell-buffer)))))

(ert-deftest emacsvox-agent-shell-ui-face-inventory-is-current ()
  "Every current non-Markdown agent-shell face should be classified."
  (let ((configured
         (sort
          (append (mapcar #'car emacsvox-agent-shell--ui-face-voice-map)
                  (seq-filter
                   #'facep
                   (mapcar #'car emacsvox-agent-shell--chat-face-voice-map))
                  emacsvox-agent-shell--ui-unvoiced-faces
                  (when (featurep 'agent-shell-annotation)
                    (append (mapcar #'car emacsvox-agent-shell--annotation-face-voice-map)
                            emacsvox-agent-shell--annotation-unvoiced-faces))
                  nil)
          (lambda (a b) (string< (symbol-name a) (symbol-name b)))))
        (current
         (sort
          (seq-filter
           (lambda (face)
             (let ((name (symbol-name face)))
               (and (string-prefix-p "agent-shell-" name)
                    (not (string-prefix-p "agent-shell-markdown-" name)))))
           (face-list))
          (lambda (a b) (string< (symbol-name a) (symbol-name b))))))
    (should (equal configured current))
    (dolist (face configured)
      (should (facep face)))
    (should-not (memq 'agent-shell-mode-line configured))))

(ert-deftest emacsvox-agent-shell-chat-labels-are-voiced-and-spoken ()
  "Optional chat overlays should contribute their visible labels to speech."
  (skip-unless (require 'agent-shell-chat-mode nil t))
  (dolist (entry emacsvox-agent-shell--chat-face-voice-map)
    (should (facep (car entry)))
    (should
     (eq (voice-setup-get-voice-for-face (car entry)) (cadr entry))))
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (setq-local
     agent-shell--state
     '((:agent-config . ((:mode-line-name . "Claude"))))
     agent-shell-chat--labeled t)
    (insert
     (propertize
      "Claude> " 'font-lock-face
      '(comint-highlight-prompt comint-highlight-prompt) 'field 'output)
     "hello\n"
     (propertize
      "<shell-maker-end-of-prompt>"
      'invisible t 'shell-maker--marker t)
     "hi there\n")
    (agent-shell-chat--relabel)
    (goto-char (point-min))
    (search-forward "hello")
    (let (spoken)
      (emacsvox-agent-shell--speak-line-around
       (lambda (&rest _)
         (setq spoken
               (emacsvox-agent-shell--prepare-speech-text
                (buffer-substring
                 (line-beginning-position) (line-end-position))))))
      (should (equal (substring-no-properties spoken) "Me. hello"))
      (should (eq (get-text-property 0 'face spoken)
                  'agent-shell-chat-me-label)))
    (search-forward "<shell-maker-end-of-prompt>")
    (backward-char (length "<shell-maker-end-of-prompt>"))
    (let (spoken)
      (emacsvox-agent-shell--speak-line-around
       (lambda (&rest _)
         (setq spoken
               (emacsvox-agent-shell--prepare-speech-text
                (buffer-substring
                 (line-beginning-position) (line-end-position))))))
      (should (equal (substring-no-properties spoken) "Claude. hi there"))
      (should (eq (get-text-property 0 'face spoken)
                  'agent-shell-chat-agent-label)))))

(ert-deftest emacsvox-agent-shell-steered-label-keeps-literal-input ()
  "Speak the visible steering label and preserve a literal marker in the prompt."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (setq-local agent-shell--state '((:agent-config . ((:mode-line-name . "Codex"))))
                agent-shell-chat--labeled t)
    (let ((prompt (propertize "Codex> " 'font-lock-face 'agent-shell-prompt 'field 'output))
          (marker (propertize "<shell-maker-end-of-prompt>" 'invisible t 'shell-maker--marker t)))
      (insert prompt (propertize "[steer] " 'agent-shell-steer-prefix t)
              "[steer] is literal\n" marker "\nDone\n\n" prompt)
      (agent-shell-chat--relabel)
      (goto-char (point-min))
      (search-forward "literal")
      (let ((emacsvox-agent-shell--chat-label-context
             (emacsvox-agent-shell--chat-label-context-at-point)))
        (should (string-match-p
                 (rx string-start "Me" (+ space) "steer. [steer] is literal" string-end)
                 (emacsvox-agent-shell--prepare-speech-text
                  (buffer-substring (pos-bol) (pos-eol)))))))))

(ert-deftest emacsvox-agent-shell-chat-labels-follow-separate-content-lines ()
  "Chat labels should describe content after whitespace-swallowing overlays."
  (skip-unless (require 'agent-shell-chat-mode nil t))
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (setq-local
     agent-shell--state
     '((:agent-config . ((:mode-line-name . "Claude"))))
     agent-shell-chat--labeled t)
    ;; Match the live layout: chat label overlays consume the whitespace
    ;; before each content line and therefore end at that line's beginning.
    (insert
     (propertize
      "Claude> " 'font-lock-face
      '(comint-highlight-prompt comint-highlight-prompt) 'field 'output)
     "\n\nhello\n"
     (propertize
      "<shell-maker-end-of-prompt>"
      'invisible t 'shell-maker--marker t)
     "\nhi there\n\n"
     (propertize
      "Claude> " 'font-lock-face
      '(comint-highlight-prompt comint-highlight-prompt) 'field 'output))
    (agent-shell-chat--relabel)
    (cl-labels
        ((speak-line-at
          (text)
          (goto-char (point-min))
          (search-forward text)
          (goto-char (match-beginning 0))
          (let (spoken)
            (emacsvox-agent-shell--speak-line-around
             (lambda (&rest _)
               (setq spoken
                     (emacsvox-agent-shell--prepare-speech-text
                      (buffer-substring
                       (line-beginning-position) (line-end-position))))))
            spoken)))
      (let ((spoken (speak-line-at "hello")))
        (should (equal (substring-no-properties spoken) "Me. hello"))
        (should (eq (get-text-property 0 'face spoken)
                    'agent-shell-chat-me-label)))
      (let ((spoken (speak-line-at "hi there")))
        (should (equal (substring-no-properties spoken) "Claude. hi there"))
        (should (eq (get-text-property 0 'face spoken)
                    'agent-shell-chat-agent-label))))))

(ert-deftest emacsvox-agent-shell-split-chat-labels-follow-only-adjacent-content ()
  "Separate display rows should name the first response line, not later ones."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (insert (propertize "<shell-maker-end-of-prompt>"
                        'shell-maker--marker t 'invisible t)
            "\n")
    (let ((answer-start (point))
          (label (propertize " Codex \n" 'face 'agent-shell-chat-agent-label)))
      (insert "answer\ncontinuation\n")
      (dolist (row `((1 2 "\n") (2 3 ,label) (3 4 "\n")
                     (4 ,answer-start "")))
        (pcase-let ((`(,start ,end ,display) row))
          (let ((overlay (make-overlay start end)))
            (overlay-put overlay 'agent-shell-chat--tag 'agent)
            (overlay-put overlay 'display display)
            (overlay-put overlay 'before-string ""))))
      (let ((source (buffer-string)))
        (goto-char answer-start)
        (let ((context (emacsvox-agent-shell--chat-label-context-at-point)))
          (should (equal (plist-get context :text) "Codex"))
          (should (eq (get-text-property 0 'face (plist-get context :text))
                      'agent-shell-chat-agent-label)))
        (forward-line)
        (should-not (emacsvox-agent-shell--chat-label-context-at-point))
        (should (equal-including-properties source (buffer-string)))))))

(ert-deftest emacsvox-agent-shell-split-prompt-source-is-crossed-as-one-unit ()
  "Character navigation must cross display label rows and hidden prompt text."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (insert "\nCodex> yes")
    (dolist (row '((2 3 me-label " Me \n")
                   (3 4 me-label "\n") (4 9 me "")))
      (pcase-let ((`(,start ,end ,tag ,display) row))
        (let ((overlay (make-overlay start end)))
          (overlay-put overlay 'agent-shell-chat--tag tag)
          (overlay-put overlay 'display display))))
    (goto-char 1)
    (should (= (emacsvox-agent-shell--horizontal-chat-destination 'forward 1) 9))
    (goto-char 9)
    (should (= (emacsvox-agent-shell--horizontal-chat-destination 'backward 1) 1))
    (goto-char 10)
    (should-not (emacsvox-agent-shell--horizontal-chat-destination 'forward 1))))

(ert-deftest emacsvox-agent-shell-empty-chat-label-overlay-is-spoken ()
  "A restored turn can carry its complete label on an empty overlay."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (insert "answer")
    (let ((overlay (make-overlay (point-min) (point-min))))
      (overlay-put overlay 'agent-shell-chat--tag 'agent)
      (overlay-put overlay 'display "")
      (overlay-put overlay 'before-string
                   (propertize "\n Codex \n" 'face 'agent-shell-chat-agent-label))
      (goto-char (point-min))
      (should (equal (plist-get (emacsvox-agent-shell--chat-label-context-at-point)
                                :text)
                     "Codex")))))

(ert-deftest emacsvox-agent-shell-header-prefers-public-session-id ()
  "Read the resolved shell's public ID, including an unset ID."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (setq-local agent-shell--state '((:session . ((:id . "private-id")))))
    (let ((agent-shell-show-session-id t)
          called)
      (cl-letf (((symbol-function 'agent-shell-session-id)
                 (lambda (&rest args)
                   (setq called (plist-get args :shell-buffer))
                   "public-id")))
        (should (equal (plist-get (emacsvox-agent-shell--header-state) :session-id)
                       "public-id"))
        (should (eq called (current-buffer))))
      (cl-letf (((symbol-function 'agent-shell-session-id)
                 (lambda (&rest _) nil)))
        (should-not (plist-get (emacsvox-agent-shell--header-state) :session-id))))))

(ert-deftest emacsvox-agent-shell-chat-quoted-marker-remains-content ()
  "Only Shell Maker's property-authenticated marker should be suppressed."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (let* ((label
            (propertize "Claude" 'face 'agent-shell-chat-agent-label))
           (emacsvox-agent-shell--chat-label-context
            (list :category 'agent-shell-chat-agent :text label))
           (marker "<shell-maker-end-of-prompt>")
           (actual
            (concat
             (propertize marker 'shell-maker--marker t 'invisible t)
             "answer"))
           (quoted (concat marker " is the delimiter")))
      (should
       (equal
        (substring-no-properties
         (emacsvox-agent-shell--prepare-speech-text actual))
        "Claude. answer"))
      (should
       (equal
        (substring-no-properties
         (emacsvox-agent-shell--prepare-speech-text quoted))
        "Claude. <shell-maker-end-of-prompt> is the delimiter")))))

(ert-deftest emacsvox-agent-shell-live-chat-prompt-announces-editability ()
  "The live chat prompt should speak its role without decorative glyphs."
  (skip-unless (require 'agent-shell-chat-mode nil t))
  (dolist (case '(("" "Me. Ready for input.")
                  ("draft" "Me. draft")))
    (with-temp-buffer
      (setq major-mode 'agent-shell-mode)
      (setq-local shell-maker--config
                  (agent-shell--make-shell-maker-config :prompt "Claude> "))
      ;; Agent Shell gives newline comment-end syntax; preserve that detail so
      ;; label parsing cannot accidentally depend on the default syntax table.
      (set-syntax-table (copy-syntax-table (syntax-table)))
      (modify-syntax-entry ?\n ">" (syntax-table))
      (setq-local
       agent-shell--state
       '((:agent-config . ((:mode-line-name . "Codex"))))
       agent-shell-chat--labeled t)
      ;; Leave a completed content line and blank separator so current Agent
      ;; Shell carries the visible label on the newline before the prompt.
      (insert "Earlier response\n\n")
      (let ((prompt-start (point)))
        (insert
         (propertize
          "Codex> " 'font-lock-face
          '(comint-highlight-prompt comint-highlight-prompt) 'field 'output)
         (car case))
        (let ((agent-shell-prompt-bar-mode nil))
          (agent-shell-chat--relabel))
        (when (equal (car case) "draft")
          (let ((draft-overlay
                 (seq-find
                  (lambda (overlay)
                    (eq (emacsvox-agent-shell--chat-overlay-tag overlay)
                        'me-draft))
                  (overlays-in prompt-start (point-max)))))
            (should draft-overlay)
            (should-not
             (emacsvox-agent-shell--chat-overlay-category draft-overlay))))
        (should
         (seq-find
          (lambda (overlay)
            (eq (emacsvox-agent-shell--chat-overlay-tag overlay)
                'me-label))
          (overlays-in (1- prompt-start) (1+ prompt-start))))
        (let* ((emacsvox-agent-shell--chat-label-context
                (emacsvox-agent-shell--chat-label-context-between
                 prompt-start (point-max)))
               (spoken
                (emacsvox-agent-shell--prepare-speech-text
                 (buffer-substring prompt-start (point-max)))))
          (should
           (equal
            (plist-get emacsvox-agent-shell--chat-label-context :text)
            "Me"))
          (should
           (plist-get emacsvox-agent-shell--chat-label-context :editable))
          (should (equal (substring-no-properties spoken) (cadr case)))
          (should-not (string-match-p "❯" spoken))
          (should (eq (get-text-property 0 'face spoken)
                      'agent-shell-chat-me-label)))))))

(ert-deftest emacsvox-agent-shell-live-prompt-speech-identifies-busy-state ()
  "Reading a live prompt gives brief status without altering input or history."
  (dolist (draft '("" "draft"))
    (with-temp-buffer
      (emacsvox-agent-shell-test--insert-live-chat-input draft)
      (let ((source (buffer-string))
            (origin (point)))
        ;; Reuse the prompt through transitions so no stale ready cue survives.
        (dolist (case '((ready agent-shell-busy-submit-queue t nil)
                        (busy agent-shell-busy-submit-queue t
                              "Agent busy.")
                        (busy agent-shell-busy-submit-steer t
                              "Agent busy.")
                        (busy agent-shell-busy-submit-steer nil
                              "Agent busy.")
                        (blocked agent-shell-busy-submit-queue t
                                 "Waiting for permission.")
                        (busy ignore t "Agent busy.")
                        (unknown ignore t "Input state unavailable.")
                        (ready agent-shell-busy-submit-steer t nil)))
          (let ((agent-shell-busy-submit-default-function (nth 1 case))
                (emacsvox-agent-shell--chat-label-context
                 (emacsvox-agent-shell--chat-label-context-at-point)))
            (setf (alist-get :supports-steering agent-shell--state) (nth 2 case))
            (cl-letf (((symbol-function 'shell-maker-busy)
                       (lambda () (memq (car case) '(busy blocked))))
                      ((symbol-function 'agent-shell--permission-pending-p)
                       (lambda () (eq (car case) 'blocked))))
              (let ((status-function (symbol-function 'agent-shell-status)))
                (cl-letf (((symbol-function 'agent-shell-status)
                           (lambda (&rest args)
                             (if (eq (car case) 'unknown) (error "No status")
                               (apply status-function args)))))
                  (should
                   (equal
                    (substring-no-properties
                     (emacsvox-agent-shell--prepare-speech-text
                      (buffer-substring (line-beginning-position) (line-end-position))))
                    (concat "Me. "
                            (if (string-empty-p draft)
                                (or (nth 3 case) "Ready for input.")
                              (concat (when (nth 3 case) (concat (nth 3 case) " "))
                                      draft)))))
                  (let ((emacsvox-agent-shell--chat-label-context
                         '(:category agent-shell-chat-me :text "Me")))
                    (should (equal (emacsvox-agent-shell--add-chat-label-for-speech
                                    "Previous instruction")
                                   "Me. Previous instruction")))))))
          (should (= origin (point)))
          (should (equal-including-properties source (buffer-string))))))))

(ert-deftest emacsvox-agent-shell-animated-prompt-keeps-semantic-speech ()
  "Heartbeat frames must not enter speech or change the editable draft."
  (dolist (draft '("" "draft"))
    (with-temp-buffer
      (emacsvox-agent-shell-test--insert-live-chat-input draft)
      (let ((source (buffer-string))
            (origin (point))
            (agent-shell-show-busy-indicator t))
        (dotimes (beat 4)
          (setf (alist-get :heartbeat agent-shell--state)
                `((:status . busy) (:value . ,beat)))
          (should-not
           (emacsvox-agent-shell-test--capture-events
             (agent-shell-chat--animate-live-marker)))
          (cl-letf (((symbol-function 'agent-shell-status)
                     (lambda (&rest _) 'busy)))
            (let ((emacsvox-agent-shell--chat-label-context
                   (emacsvox-agent-shell--chat-label-context-at-point)))
              (should
               (equal
                (substring-no-properties
                 (emacsvox-agent-shell--prepare-speech-text
                  (buffer-substring (line-beginning-position) (line-end-position))))
                (concat "Me. Agent busy."
                        (unless (string-empty-p draft) (concat " " draft)))))))
          (should (= origin (point)))
          (should (equal-including-properties source (buffer-string))))))))

(ert-deftest emacsvox-agent-shell-live-prompt-line-speech-crosses-field-boundary ()
  "Physical and visual speech agree at live input without changing fields."
  (skip-unless (require 'agent-shell-chat-mode nil t))
  (dolist (case '(("" "Me. Ready for input.")
                  ("draft" "Me. draft")
                  ("first\nsecond" "second")))
    (save-window-excursion
      (with-temp-buffer
        (emacsvox-agent-shell-test--insert-live-chat-input (car case))
        (set-window-buffer (selected-window) (current-buffer))
        (goto-char (point-max))
        (let ((inhibit-field-text-motion nil)
              (source (buffer-substring (point-min) (point-max)))
              (origin (point))
              spoken)
          (should-not (get-pos-property (point) 'field))
          ;; Batch Emacs cannot lay out the live prompt's display overlay.
          ;; These short rows have the same physical and visual source bounds.
          (cl-letf
              (((symbol-function 'emacsvox-agent-shell--visual-line-source-bounds)
                (lambda ()
                  (let ((inhibit-field-text-motion t))
                    (cons (line-beginning-position) (line-end-position))))))
            (dolist (wrapper '(emacsvox-agent-shell--speak-line-around
                               emacsvox-agent-shell--speak-visual-line-around))
              (let ((text
                     (funcall
                      wrapper
                      (lambda ()
                        ;; Label lookup must not relax fields for its caller.
                        (should-not inhibit-field-text-motion)
                        (let ((inhibit-field-text-motion t))
                          (emacsvox-agent-shell--prepare-speech-text
                           (buffer-substring
                            (line-beginning-position) (line-end-position))))))))
                (should (equal (substring-no-properties text) (cadr case)))
                (should-not (string-match-p "❯" text))
                (push text spoken))))
          (should (equal-including-properties (car spoken) (cadr spoken)))
          (when (string-prefix-p "Me" (cadr case))
            (should (eq (get-text-property 0 'face (car spoken))
                        'agent-shell-chat-me-label)))
          (should (= (point) origin))
          (should
           (equal-including-properties
            source (buffer-substring (point-min) (point-max)))))))))

(ert-deftest emacsvox-agent-shell-live-input-empty-visual-range-speaks ()
  "Display-only prompt positions must still announce the editable draft."
  (skip-unless (require 'agent-shell-chat-mode nil t))
  (dolist (draft '("" "draft" "first\nsecond"))
    (dolist (reversed '(nil t))
      (with-temp-buffer
        (let* ((input (emacsvox-agent-shell-test--insert-live-chat-input draft))
               (prompt-start (marker-position (car comint-last-prompt)))
               (source (buffer-string))
               (emacsvox-aural-source-transform-function
                #'emacsvox-agent-shell--prepare-speech-text)
               spoken)
          (goto-char (car input))
          (cl-letf
              (((symbol-function 'emacsvox-agent-shell--visual-line-source-bounds)
                (lambda ()
                  (cons (+ prompt-start (if reversed 1 0)) prompt-start)))
               ((symbol-function 'vertical-motion)
                (lambda (lines &rest _)
                  (goto-char
                   (if (zerop lines) prompt-start
                     (save-excursion
                       (goto-char (car input))
                       (forward-line 1)
                       (point))))))
               ((symbol-function 'tts-speak)
                (lambda (text) (push (substring-no-properties text) spoken))))
            (emacsvox-agent-shell--speak-visual-line-around
             (lambda () (ert-fail "Empty display range reached core speech"))))
          (should (equal spoken
                         (list (if (string-empty-p draft)
                                   "Me. Ready for input."
                                 (concat "Me. " (car (split-string draft "\n")))))))
          (should (= (point) (car input)))
          (should (equal-including-properties source (buffer-string))))))))

(ert-deftest emacsvox-agent-shell-live-input-graphical-expansion-from-fold ()
  "M-/ reads the visible word in a draft and leaves the response folded."
  (skip-unless (display-graphic-p))
  (require 'agent-shell-chat-mode)
  (require 'dabbrev)
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((agent-shell-mode-hook '(emacsvox-agent-shell--buffer-setup))
            (dabbrev-check-other-buffers nil) (dabbrev-check-all-buffers nil)
            (emacsvox-speak-messages nil) (last-command nil))
        (agent-shell-mode)
        (insert "Output\n")
        (agent-shell-ui-update-fragment
         (agent-shell-ui-make-fragment-model
          :namespace-id "fruit" :block-id "example" :label-left "Ran example"
          :body "Try pineapple here.")
         :expanded nil :navigation 'never)
        (goto-char (point-max))
        (let ((inhibit-read-only t)) (insert "\n\n"))
        (let ((source (save-excursion (search-backward "pineapple")))
              (start (car (emacsvox-agent-shell-test--insert-live-chat-input "pin"))))
          (goto-char (point-max))
          (redisplay t)
          (should (invisible-p source))
          (should (eq (key-binding (kbd "M-/")) 'dabbrev-expand))
          (pcase-let ((`(,wire ,plans ,history ,_)
                       (emacsvox-test--command-output
                        (lambda () (interactive) (execute-kbd-macro (kbd "M-/"))))))
            (redisplay t)
            (should (equal (buffer-substring-no-properties start (point)) "pineapple"))
            (should (invisible-p source))
            (cl-loop for pos from start below (point) do
                     (should (pos-visible-in-window-p pos))
                     (should-not (invisible-p pos)))
            (should (string-search "q {pineapple " wire))
            (should (string-search "pineapple" history))
            (should (= (length plans) 1))
            (should (eq 'dabbrev (plist-get (emacsvox-aural-concrete-plan-context
                                             (car plans)) :module)))))))))

(ert-deftest emacsvox-agent-shell-live-input-graphical-visual-speech ()
  "Real prompt overlays speak current busy state without mocked row bounds."
  (skip-unless (display-graphic-p))
  (skip-unless (require 'agent-shell-chat-mode nil t))
  (dolist (draft '("" "draft" "first\nsecond"))
    (save-window-excursion
      (with-temp-buffer
        (let* ((agent-shell-show-busy-indicator t)
               (input (emacsvox-agent-shell-test--insert-live-chat-input draft))
               (emacsvox-aural-source-transform-function
                #'emacsvox-agent-shell--prepare-speech-text))
          (set-window-buffer (selected-window) (current-buffer))
          (redisplay t)
          (dolist (case '((ready agent-shell-busy-submit-queue nil 0)
                          (busy agent-shell-busy-submit-queue "Agent busy." 0)
                          (busy agent-shell-busy-submit-queue "Agent busy." 1)
                          (busy agent-shell-busy-submit-queue "Agent busy." 2)
                          (busy agent-shell-busy-submit-queue "Agent busy." 3)
                          (busy agent-shell-busy-submit-steer "Agent busy." 0)))
            (let ((agent-shell-busy-submit-default-function (nth 1 case)))
              (setf (alist-get :supports-steering agent-shell--state) t)
              (setf (alist-get :heartbeat agent-shell--state)
                    `((:status . ,(car case)) (:value . ,(nth 3 case))))
              (agent-shell-chat--animate-live-marker)
              (redisplay t)
              (dolist (position (list (1+ (marker-position (car comint-last-prompt)))
                                     (car input)))
                (goto-char position)
                (let (spoken)
                  (cl-letf (((symbol-function 'shell-maker-busy)
                             (lambda () (eq (car case) 'busy)))
                            ((symbol-function 'agent-shell--permission-pending-p) #'ignore)
                            ((symbol-function 'tts-speak)
                             (lambda (text)
                               (push (substring-no-properties text) spoken))))
                    (emacsvox-agent-shell--speak-visual-line-around
                     #'emacsvox-speak-visual-line))
                  (should
                   (equal spoken
                          (list (concat "Me. "
                                        (if (string-empty-p draft)
                                            (or (nth 2 case) "Ready for input.")
                                          (concat (when (nth 2 case)
                                                    (concat (nth 2 case) " "))
                                                  (car (split-string draft "\n"))))))))
                  (should (= position (point))))))))))))

(ert-deftest emacsvox-agent-shell-live-input-graphical-wrapped-speech ()
  "Streaming above a wrapped draft preserves point, input and visual speech."
  (skip-unless (display-graphic-p))
  (skip-unless (require 'agent-shell-chat-mode nil t))
  (save-window-excursion
    (with-temp-buffer
      (let* ((draft (concat (apply #'concat (make-list 100 "word ")) "LAST"))
             (agent-shell-busy-submit-default-function #'agent-shell-busy-submit-queue)
             (input (emacsvox-agent-shell-test--insert-live-chat-input draft))
             (emacsvox-aural-source-transform-function
              #'emacsvox-agent-shell--prepare-speech-text)
             spoken)
        (set-window-buffer (selected-window) (current-buffer))
        (setq-local agent-shell--state
                    (agent-shell--make-state
                     :buffer (current-buffer)
                     :agent-config '((:mode-line-name . "Codex"))))
        ;; Use the real renderer and prompt markers, with point inside input.
        (setq-local comint-last-output-start (copy-marker (point-min)))
        (goto-char (+ (car input) 10))
        (agent-shell--update-fragment
         :state agent-shell--state :block-id "streaming-response"
         :body "Output arriving while the draft is being edited."
         :create-new t :above-last-prompt t)
        (should (= (point) (+ (marker-position (cdr comint-last-prompt)) 10)))
        (should (equal (buffer-substring-no-properties
                        (cdr comint-last-prompt) (point-max)) draft))
        (let ((agent-shell-prompt-bar-mode nil))
          (agent-shell-chat--relabel))
        (setq input (cons (marker-position (cdr comint-last-prompt)) (point-max)))
        (goto-char (car input))
        (redisplay t)
        (cl-letf (((symbol-function 'shell-maker-busy) (lambda () t))
                  ((symbol-function 'agent-shell--permission-pending-p) #'ignore)
                  ((symbol-function 'tts-speak)
                   (lambda (text) (push (substring-no-properties text) spoken))))
          (emacsvox-agent-shell--speak-visual-line-around
           #'emacsvox-speak-visual-line)
          (should (string-prefix-p "Me. Agent busy. word"
                                  (car spoken)))
          (should-not (string-match-p "LAST" (car spoken)))
          (goto-char (point-max))
          (emacsvox-agent-shell--speak-visual-line-around
           #'emacsvox-speak-visual-line)
          (should (string-match-p "LAST" (car spoken)))
          (should-not (string-prefix-p "Me" (car spoken))))))))

(ert-deftest emacsvox-agent-shell-response-graphical-bidirectional-speech ()
  "Indented response rows must be reached and spoken in both directions."
  (skip-unless (display-graphic-p))
  (skip-unless (require 'agent-shell-chat-mode nil t))
  (dolist (response (list "RESPONSE is ready."
                         (concat "RESPONSE" (apply #'concat
                                                   (make-list 15 "abcdefghijklmnopqrstuvwxyz")))
                         (concat "RESPONSE "
                                 (apply #'concat (make-list 100 "word "))
                                 "END")))
    (save-window-excursion
      (with-temp-buffer
        (setq major-mode 'agent-shell-mode)
        (setq-local agent-shell--state
                    '((:agent-config . ((:mode-line-name . "Codex"))))
                    agent-shell-chat--labeled t)
        (insert (propertize "Codex> " 'field 'output
                            'font-lock-face '(comint-highlight-prompt)
                            'inhibit-line-move-field-capture t)
                "A question\ncontinued question\n"
                (propertize "\n" 'field 'boundary
                            'inhibit-line-move-field-capture t)
                (propertize "<shell-maker-end-of-prompt>"
                            'field 'output 'invisible t
                            'shell-maker--marker t)
                (propertize "\n" 'field 'output
                            'inhibit-line-move-field-capture t))
        (let ((response-start (point))
              (emacsvox-aural-source-transform-function
               #'emacsvox-agent-shell--prepare-speech-text)
              downward upward)
          (insert (propertize response 'field 'output
                              'line-prefix "  " 'wrap-prefix "  ")
                  (propertize "\n\n" 'field 'output))
          (agent-shell-chat--relabel)
          (visual-line-mode 1)
          (set-window-buffer (selected-window) (current-buffer))
          (redisplay t)
          (dolist (direction '(down up))
            (goto-char (if (eq direction 'down) (point-min) (point-max)))
            (let* ((command (if (eq direction 'down) 'next-line 'previous-line))
                   (wrapper (if (eq direction 'down)
                                #'emacsvox-agent-shell--next-line-around
                              #'emacsvox-agent-shell--previous-line-around))
                   (last-command nil)
                   (temporary-goal-column nil)
                   (goal-column nil))
              (dotimes (_ 30)
                (let ((this-command command)
                      (ems--interactive-fn-name command))
                  (emacsvox-agent-shell--vertical-navigation-pre-command)
                  (cl-letf (((symbol-function 'tts-speak)
                             (lambda (text)
                               (should-not (string-match-p "shell-maker" text))
                               (when (and (>= (point) response-start)
                                          (< (point) (+ response-start
                                                        (length response))))
                                 (if (eq direction 'down)
                                     (push (substring-no-properties text) downward)
                                   (push (substring-no-properties text) upward)))))
                            ((symbol-function 'emacsvox-icon) #'ignore))
                    (condition-case nil
                        (funcall wrapper (symbol-function command) 1)
                      ((beginning-of-buffer end-of-buffer) nil)))
                  (emacsvox-agent-shell--vertical-navigation-post-command)
                  ;; Consecutive arrow keys retain the goal column.  Resetting
                  ;; this between steps hides the marker/indent regression.
                  (setq last-command command)))))
          (should downward)
          (should (equal (nreverse downward) upward))
          (should (string-prefix-p "Codex. RESPONSE" (car upward)))
          (unless (string-search " " response)
            (should (equal (apply #'concat upward) (concat "Codex. " response))))
          (should (equal-including-properties
                   response (buffer-substring-no-properties
                             response-start (+ response-start (length response))))))))))

(ert-deftest emacsvox-agent-shell-divider-graphical-bidirectional-speech ()
  "Rendered dividers have feedback once per visit, without silent arrow stops."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-advice)
  (require 'agent-shell-markdown)
  (let ((installed (advice-member-p
                    #'emacsvox-agent-shell--speak-visual-line-around
                    'emacsvox-speak-visual-line)))
    (unwind-protect
        (progn
          (unless installed
            (advice-add 'emacsvox-speak-visual-line :around
                        #'emacsvox-agent-shell--speak-visual-line-around))
          (dolist (case '(("---" separator) ("***" decorative)
                          ("___" separator) ("  ----  " decorative)
                          ("> ---" separator "---") ("> > ***" decorative "***")
                          ("> ---" separator "---" agent-shell-viewport-view-mode)))
            (dolist (punctuation '(some all))
              (save-window-excursion
                (with-temp-buffer
                  (setq major-mode (or (nth 3 case) 'agent-shell-mode))
                  (insert "Subject: sample response\n\n" (car case)
                          "\n\nMonitoring condition cleared\n")
                  (add-text-properties (point-min) (point-max)
                                       '(field output line-prefix "  " wrap-prefix "  "))
                  (agent-shell-markdown-replace-markup :complete t)
                  (visual-line-mode 1)
                  (set-window-buffer (selected-window) (current-buffer))
                  (redisplay t)
                  (let* ((source (buffer-string))
                         (tts-punctuation-mode punctuation)
                         (tts-quiet nil)
                         (tts-speaker-process 'speaker)
                         (emacsvox-audio-indentation nil)
                         (emacsvox-show-point nil)
                         (divider (if (eq punctuation 'all)
                                      (or (nth 2 case) (string-trim (car case)))
                                    (cadr case))))
                    (cl-letf (((symbol-function 'process-live-p)
                               (lambda (process) (eq process 'speaker))))
                      (cl-labels
                          ((feedback
                             (events)
                             (mapcar
                              (lambda (event)
                                (if (eq (car event) 'submit)
                                    (string-trim (substring-no-properties (cadr event)))
                                  (plist-get (nth 2 event) :line-condition)))
                              (seq-filter
                               (lambda (event) (memq (car event) '(submit submit-actions)))
                               events))))
                        ;; Explicit line reading must also work at either display anchor.
                        (goto-char (point-min))
                        (forward-line 2)
                        (dolist (position (list (point) (line-end-position)))
                          (goto-char position)
                          (should
                           (equal
                            (feedback (emacsvox-agent-shell-test--capture-presentations
                                       (emacsvox-speak-visual-line)))
                            (list divider))))
                        (dolist (direction '(down up))
                          (goto-char (point-min))
                          (when (eq direction 'up) (forward-line 4))
                          (let* ((command (if (eq direction 'down) 'next-line 'previous-line))
                                 (wrapper (if (eq direction 'down)
                                              #'emacsvox-agent-shell--next-line-around
                                            #'emacsvox-agent-shell--previous-line-around))
                                 (last-command nil)
                                 (temporary-goal-column nil)
                                 (goal-column nil)
                                 visits)
                            (dotimes (_ 4)
                              (let ((this-command command)
                                    (ems--interactive-fn-name command))
                                (emacsvox-agent-shell--vertical-navigation-pre-command)
                                (unwind-protect
                                    (push
                                     (feedback
                                      (emacsvox-agent-shell-test--capture-presentations
                                       (funcall wrapper (symbol-function command) 1)))
                                     visits)
                                  (emacsvox-agent-shell--vertical-navigation-post-command))
                                (setq last-command command)))
                            (should
                             (equal (nreverse visits)
                                    (list '(empty) (list divider) '(empty)
                                          (list (if (eq direction 'down)
                                                    "Monitoring condition cleared"
                                                  "Subject: sample response")))))))
                        (should (equal-including-properties source (buffer-string)))))))))))
      (unless installed
        (advice-remove 'emacsvox-speak-visual-line
                       #'emacsvox-agent-shell--speak-visual-line-around)))))

(ert-deftest emacsvox-agent-shell-live-input-horizontal-boundaries-are-semantic ()
  "Character motion should stop at live input edges without core artifacts."
  (skip-unless (require 'agent-shell-chat-mode nil t))
  (dolist (draft '("" "draft"))
    (with-temp-buffer
      (pcase-let* ((`(,start . ,end)
                    (emacsvox-agent-shell-test--insert-live-chat-input draft))
                   (forward-origin (if (< start end) (1- end) end)))
        (should (equal (emacsvox-agent-shell--live-input-bounds)
                       (cons start end)))
        (dolist
            (case
             `((left-char
                emacsvox-agent-shell--backward-char-around
                ,start ,start "Beginning of input")
               (backward-char
                emacsvox-agent-shell--backward-char-around
                ,start ,start "Beginning of input")
               (right-char
                emacsvox-agent-shell--forward-char-around
                ,forward-origin ,end "End of input")
               (forward-char
                emacsvox-agent-shell--forward-char-around
                ,forward-origin ,end "End of input")))
          (pcase-let ((`(,target ,wrapper ,origin ,destination ,message)
                       case))
            (goto-char origin)
            (let ((ems--interactive-fn-name target)
                  original-called submission artifacts)
              (cl-letf
                  (((symbol-function
                     'emacsvox-agent-shell--submit-text-feedback)
                    (lambda (&rest arguments)
                      (setq submission arguments)))
                   ((symbol-function 'emacsvox-icon)
                    (lambda (&rest arguments)
                      (push (cons 'icon arguments) artifacts)))
                   ((symbol-function 'tts-speak)
                    (lambda (&rest arguments)
                      (push (cons 'speak arguments) artifacts)))
                   ((symbol-function 'message)
                    (lambda (&rest arguments)
                      (push (cons 'message arguments) artifacts))))
                (funcall wrapper
                         (lambda (&rest _)
                           (setq original-called t))))
              (should-not original-called)
              (should (= (point) destination))
              (should-not ems--interactive-fn-name)
              (should-not artifacts)
              (should (= (length submission) 3))
              (should (equal (car submission) message))
              (should
               (equal
                (cadr submission)
                (list :role 'agent-user-prompt
                      :events (list 'boundary-entered))))
              (should (eq (nth 2 submission) 'navigation)))))))))

(ert-deftest emacsvox-agent-shell-input-edges-rearm-after-a-pause-or-other-input ()
  "A streaming reply must not retrigger a warning under a held arrow."
  (skip-unless (require 'agent-shell-chat-mode nil t))
  (dolist (key '(right-char left-char forward-char backward-char))
    (with-temp-buffer
      (let* ((back (memq key '(left-char backward-char)))
             (wrapper (if back #'emacsvox-agent-shell--backward-char-around
                        #'emacsvox-agent-shell--forward-char-around))
             (expected (if back "Beginning of input" "End of input"))
             (bounds (emacsvox-agent-shell-test--insert-live-chat-input "Pears"))
             (num-input-keys 10) (now 1.0) (this-command key) current-prefix-arg
             spoken)
        (goto-char (if back (car bounds) (cdr bounds)))
        (cl-letf (((symbol-function 'float-time) (lambda (&optional _) now))
                  ((symbol-function 'emacsvox-agent-shell--submit-text-feedback)
                   (lambda (text &rest _) (push text spoken))))
          (cl-flet ((move ()
                      (let ((ems--interactive-fn-name key))
                        (cl-incf num-input-keys)
                        (funcall wrapper #'ignore 1)
                        (should-not ems--interactive-fn-name))))
            (dotimes (_ 5)
              (save-excursion
                (goto-char (point-min))
                (let ((inhibit-read-only t)) (insert "Stream ")))
              (cl-incf now 0.18)
              (move))
            (should (equal spoken (list expected)))
            (cl-incf now 0.75)
            (move)
            (cl-incf num-input-keys)
            (move)
            (let ((current-prefix-arg 1)) (move))
            (should (equal spoken (make-list 4 expected)))))))))

(ert-deftest emacsvox-agent-shell-live-input-visual-boundaries-read-only-input ()
  "Visual-line boundary motion should omit the prompt and point highlight."
  (skip-unless (require 'agent-shell-chat-mode nil t))
  (with-temp-buffer
    (pcase-let* ((`(,start . ,end)
                  (emacsvox-agent-shell-test--insert-live-chat-input
                   "when editing"))
                 (visual-start (- start (length "Codex> "))))
      (dolist
          (case
           `((beginning-of-visual-line
              emacsvox-agent-shell--beginning-of-visual-line-around
              ,end ,start)
             (end-of-visual-line
              emacsvox-agent-shell--end-of-visual-line-around
              ,start ,end)))
        (pcase-let ((`(,target ,wrapper ,origin ,destination) case))
          (goto-char origin)
          (let ((ems--interactive-fn-name target)
                (emacsvox-show-point t)
                original-called
                submissions)
            (cl-letf
                (((symbol-function
                   'emacsvox-agent-shell--visual-line-source-bounds)
                  (lambda () (cons visual-start end)))
                 ((symbol-function 'tts-speak)
                  (lambda (text)
                    (push
                     (list (substring-no-properties text)
                           emacsvox-show-point
                           emacsvox-agent-shell--chat-label-context)
                     submissions))))
              (should
               (eq
                (funcall
                 wrapper
                 (lambda (&rest _)
                   (setq original-called t)
                   (goto-char destination)
                   'moved)
                 1)
                'moved)))
            (should original-called)
            (should (= (point) destination))
            (should-not ems--interactive-fn-name)
            (should
             (equal submissions '(("when editing" nil nil))))))))))

(ert-deftest emacsvox-agent-shell-visual-input-boundaries-keep-normal-scope ()
  "Visual-line boundary adapters should leave other buffers to core speech."
  (with-temp-buffer
    (insert "ordinary text")
    (dolist
        (case
         '((beginning-of-visual-line
            emacsvox-agent-shell--beginning-of-visual-line-around)
           (end-of-visual-line
            emacsvox-agent-shell--end-of-visual-line-around)))
      (pcase-let ((`(,target ,wrapper) case))
        (let ((ems--interactive-fn-name target)
              original-called
              manually-spoken)
          (cl-letf (((symbol-function 'tts-speak)
                     (lambda (&rest _)
                       (setq manually-spoken t))))
            (should
             (eq
              (funcall wrapper
                       (lambda (&rest _)
                         (setq original-called t)
                         'moved)
                       1)
              'moved)))
          (should original-called)
          (should-not manually-spoken)
          (should (eq ems--interactive-fn-name target)))))))

(ert-deftest emacsvox-agent-shell-historical-input-skips-hidden-prompt-source ()
  "Character motion should cross a displayed Me prompt without artifacts."
  (skip-unless (require 'agent-shell-chat-mode nil t))
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (setq-local
     agent-shell--state
     '((:agent-config . ((:mode-line-name . "Codex"))))
     agent-shell-chat--labeled t)
    (insert "Earlier response\n\n")
    (let ((prompt-start (point)))
      (insert
       (propertize
        "Codex> " 'font-lock-face
        '(comint-highlight-prompt comint-highlight-prompt) 'field 'output))
      (let ((input-start (point)))
        (insert "yes\n")
        (insert
         (propertize
          "<shell-maker-end-of-prompt>"
          'invisible t 'shell-maker--marker t)
         "\nAgent response")
        (agent-shell-chat--relabel)
        (let ((prompt-overlay
               (seq-find
                (lambda (overlay)
                  (eq (emacsvox-agent-shell--chat-overlay-tag overlay)
                      'me))
                (overlays-at (1- input-start)))))
          (should prompt-overlay)
          (should (equal (overlay-get prompt-overlay 'display) ""))
          (should (= (overlay-end prompt-overlay) input-start)))
        (cl-labels
            ((move
              (wrapper command origin destination)
              (goto-char origin)
              (let ((ems--interactive-fn-name command)
                    (tts-stop-immediately t)
                    original-called events)
                (cl-letf
                    (((symbol-function 'tts-stop)
                      (lambda (&rest _) (push '(stop) events)))
                     ((symbol-function 'tts-letter)
                      (lambda (&rest arguments)
                        (push (cons 'letter arguments) events)))
                     ((symbol-function 'tts-speak)
                      (lambda (&rest arguments)
                        (push (cons 'speak arguments) events)))
                     ((symbol-function 'tts-dispatch)
                      (lambda (&rest arguments)
                        (push (cons 'dispatch arguments) events)))
                     ((symbol-function 'emacsvox-icon)
                      (lambda (&rest arguments)
                        (push (cons 'icon arguments) events))))
                  (funcall
                   wrapper
                   (lambda (&rest _)
                     (setq original-called t))))
                (should-not original-called)
                (should (= (point) destination))
                (should-not ems--interactive-fn-name)
                (should-not (assq 'icon events))
                (should-not (member '(speak "") events))
                (nreverse events))))
          ;; Going back from `y' skips the hidden "Codex> " source and lands
          ;; on its preceding newline.  Reversing direction reaches and speaks
          ;; `y' in one step rather than emitting an ellipses earcon.
          (dolist
              (case
               `((emacsvox-agent-shell--backward-char-around
                  left-char ,input-start ,(1- prompt-start))
                 (emacsvox-agent-shell--backward-char-around
                  backward-char ,input-start ,(1- prompt-start))))
            (pcase-let ((`(,wrapper ,command ,origin ,destination) case))
              (should
               (member '(speak "newline")
                       (move wrapper command origin destination)))))
          (dolist
              (case
               `((emacsvox-agent-shell--forward-char-around
                  right-char ,(1- prompt-start) ,input-start)
                 (emacsvox-agent-shell--forward-char-around
                  forward-char ,(1- prompt-start) ,input-start)))
            (pcase-let ((`(,wrapper ,command ,origin ,destination) case))
              (should
               (member '(letter "y")
                       (move wrapper command origin destination))))))))))

(ert-deftest emacsvox-agent-shell-horizontal-motion-keeps-normal-scope ()
  "The live-input guard should leave ordinary horizontal motion untouched."
  (skip-unless (require 'agent-shell-chat-mode nil t))
  (with-temp-buffer
    (pcase-let* ((`(,start . ,end)
                  (emacsvox-agent-shell-test--insert-live-chat-input "draft")))
      (dolist
          (case
           `((left-char emacsvox-agent-shell--backward-char-around ,(1+ start))
             (backward-char
              emacsvox-agent-shell--backward-char-around ,(1+ start))
             (right-char emacsvox-agent-shell--forward-char-around ,start)
             (forward-char emacsvox-agent-shell--forward-char-around ,start)))
        (pcase-let ((`(,target ,wrapper ,origin) case))
          (goto-char origin)
          (let ((ems--interactive-fn-name target)
                original-called submission)
            (cl-letf
                (((symbol-function
                   'emacsvox-agent-shell--submit-text-feedback)
                  (lambda (&rest arguments)
                    (setq submission arguments))))
              (should
               (eq
                (funcall wrapper
                         (lambda (&rest _)
                           (setq original-called t)
                           'moved))
                'moved)))
            (should original-called)
            (should-not submission)
            ;; Leave the marker for core character speech to consume.
            (should (eq ems--interactive-fn-name target)))))
      ;; A point in the historical transcript is outside the live input.
      (goto-char (point-min))
      (let ((ems--interactive-fn-name 'left-char)
            original-called)
        (emacsvox-agent-shell--backward-char-around
         (lambda (&rest _) (setq original-called t)))
        (should original-called)
        (should (eq ems--interactive-fn-name 'left-char)))
      (should (< start end))))
  ;; The same advice is globally installed, so mode scoping is essential.
  (with-temp-buffer
    (insert "ordinary")
    (goto-char (point-max))
    (let ((ems--interactive-fn-name 'right-char)
          original-called)
      (emacsvox-agent-shell--forward-char-around
       (lambda (&rest _) (setq original-called t)))
      (should original-called)
      (should (eq ems--interactive-fn-name 'right-char)))))

(ert-deftest emacsvox-agent-shell-chat-navigation-is-directionally-symmetric ()
  "Synthetic chat rows should not duplicate or mislabel upward speech."
  (skip-unless (require 'agent-shell-chat-mode nil t))
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (setq-local
     agent-shell--state
     '((:agent-config . ((:mode-line-name . "Codex"))))
     agent-shell-chat--labeled t)
    (let (prompt-start question-start question-end
          marker-start thought-start thought-end)
      (setq prompt-start (point))
      (insert
       (propertize
        "Codex> " 'font-lock-face
        '(comint-highlight-prompt comint-highlight-prompt) 'field 'output))
      (setq question-start (point))
      (insert "where were we?")
      (setq question-end (point))
      (insert "\n")
      (setq marker-start (point))
      (insert
       (propertize
        "<shell-maker-end-of-prompt>"
        'invisible t 'shell-maker--marker t)
       "\n\n")
      (setq thought-start (point))
      (insert "▶ Thought")
      (setq thought-end (point))
      (agent-shell-chat--relabel)
      (cl-labels
          ((speech-for
            (start end)
            (let ((emacsvox-agent-shell--chat-label-context
                   (emacsvox-agent-shell--chat-label-context-between
                    start end))
                  (emacsvox-agent-shell--vertical-navigation-active-p t))
              (unless
                  (emacsvox-agent-shell--synthetic-agent-row-p start end)
                (substring-no-properties
                 (emacsvox-agent-shell--prepare-speech-text
                  (buffer-substring start end)))))))
        ;; Downward motion lands directly on each content row.
        (should
         (equal
          (mapcar
           (lambda (bounds) (speech-for (car bounds) (cdr bounds)))
           (list
            (cons question-start question-end)
            (cons thought-start thought-end)))
          '("Me. where were we?" "Codex. ▶ Thought")))
        ;; Upward motion also visits the hidden marker span that backs the
        ;; agent label.  It must not repeat Thought.
        (should
         (equal
          (delq
           nil
           (mapcar
            (lambda (bounds) (speech-for (car bounds) (cdr bounds)))
            (list
             (cons thought-start thought-end)
             (cons marker-start thought-end)
             (cons prompt-start question-end))))
          '("Codex. ▶ Thought" "Me. where were we?"))))
      (let ((emacsvox-agent-shell--vertical-navigation-active-p t)
            called)
        (goto-char marker-start)
        (cl-letf
            (((symbol-function 'beginning-of-visual-line)
              (lambda (&rest _) (goto-char marker-start)))
             ((symbol-function 'end-of-visual-line)
              (lambda (&rest _) (goto-char thought-end))))
          (emacsvox-agent-shell--speak-visual-line-around
           (lambda (&rest _) (setq called t))))
        (should-not called)))))

(ert-deftest emacsvox-agent-shell-chat-navigation-escapes-stalled-display-row ()
  "Vertical motion should escape a chat row even when core motion stalls."
  (with-temp-buffer
    (insert "xabcdefghijy")
    (setq major-mode 'agent-shell-mode)
    (let ((bounds (cons 2 10)))
      (dolist
          (case
           '((next-line emacsvox-agent-shell--next-line-around 2 11)
             (previous-line
              emacsvox-agent-shell--previous-line-around 10 1)))
        (pcase-let ((`(,command ,wrapper ,origin ,destination) case))
          (goto-char origin)
          (let ((ems--interactive-fn-name command)
                (line-move-visual t)
                (visual-line-mode t)
                (original-calls 0)
                presentations)
            (cl-letf
                (((symbol-function
                   'emacsvox-agent-shell--chat-navigation-source-bounds)
                  (lambda ()
                    (and (<= (car bounds) (point) (cdr bounds)) bounds)))
                 ((symbol-function
                   'emacsvox-agent-shell--end-of-prompt-marker-line-p)
                  (lambda () nil))
                 ((symbol-function
                   'emacsvox-agent-shell--present-current-navigation-line)
                  (lambda () (push (point) presentations))))
              (should
               (eq
                (funcall
                 wrapper
                 (lambda (&rest _)
                   (cl-incf original-calls)
                   'stalled)
                 1)
                'stalled)))
            (should (= original-calls 1))
            (should (= (point) destination))
            (should (equal presentations (list destination)))))))))

(ert-deftest emacsvox-agent-shell-chat-navigation-escapes-row-before-label ()
  "Down must leave a status row when visual motion stalls before a Me label."
  (skip-unless (require 'agent-shell-chat-mode nil t))
  (save-window-excursion
    (with-temp-buffer
      (set-window-buffer (selected-window) (current-buffer))
      (setq major-mode 'agent-shell-mode)
      (setq-local agent-shell--state
                  '((:agent-config . ((:mode-line-name . "Codex"))))
                  agent-shell-chat--labeled t)
      (insert "Cancelled\n\n")
      (let ((prompt-start (point)) question-start)
	(insert (propertize "Codex> " 'font-lock-face 'comint-highlight-prompt))
	(setq question-start (point))
	(insert "go on\n")
	(insert (propertize "<shell-maker-end-of-prompt>"
                            'invisible t 'shell-maker--marker t))
	(insert "\nNext response\n")
	;; Preserve the older multiline before-string geometry explicitly.
	;; New upstream labels start on prompt characters instead, so they no
	;; longer reproduce this particular redisplay stall before the label.
	(let ((label (make-overlay (1- prompt-start) prompt-start)))
	  (overlay-put label 'agent-shell-chat--tag 'me-label)
	  (overlay-put label 'before-string "\n Me \n")
	  (overlay-put label 'display ""))
	(dolist (case '((next-line emacsvox-agent-shell--next-line-around 1)
			(previous-line emacsvox-agent-shell--previous-line-around -1)))
          (pcase-let ((`(,command ,wrapper ,count) case))
            (goto-char (point-min))
            (let ((ems--interactive-fn-name command)
                  (line-move-visual t)
                  (visual-line-mode t)
                  presentations)
              (cl-letf (((symbol-function 'emacsvox-agent-shell--visual-line-source-bounds)
			 ;; Batch Emacs has no redisplay geometry.  This short
			 ;; status line occupies one visual row in the live UI.
			 (lambda () (cons (line-beginning-position) (line-end-position))))
			((symbol-function 'emacsvox-agent-shell--present-current-navigation-line)
			 (lambda () (push (point) presentations))))
		;; Emacs can stall on the preceding status row without ever
		;; putting point inside the multiline label's overlay.
		(funcall wrapper (lambda (&rest _) nil) count))
              (should (<= prompt-start (point) question-start))
              (should (equal presentations (list (point)))))))
	;; A zero count and movement onto an ordinary row still keep their
	;; original destination instead of skipping content near a chat label.
	(dolist (count '(0 1))
          (goto-char (point-min))
          (let ((ems--interactive-fn-name 'next-line)
		(line-move-visual t)
		(visual-line-mode t))
            (cl-letf (((symbol-function 'emacsvox-agent-shell--present-current-navigation-line) #'ignore))
              (emacsvox-agent-shell--next-line-around
               (lambda (&rest _) (when (= count 1) (goto-char 3))) count))
            (should (= (point) (if (= count 0) (point-min) 3)))))))))

(ert-deftest emacsvox-agent-shell-chat-navigation-crosses-label-padding ()
  "The Me label's blank source rows must not trap vertical navigation."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (insert "Earlier response\n")
    (let ((surplus-start (point)) label-start prompt-start presentations)
      (insert "\n")
      (setq label-start (point))
      (insert "\n")
      (setq prompt-start (point))
      (insert "Codex> Input\n")
      ;; Match Agent Shell's live multiline label and hidden surplus newline.
      (let ((surplus (make-overlay surplus-start label-start))
            (label (make-overlay label-start prompt-start)))
        (overlay-put surplus 'agent-shell-chat--tag 'me-surplus)
        (overlay-put surplus 'display "")
        (overlay-put label 'agent-shell-chat--tag 'me-label)
        (overlay-put label 'before-string "\n Me \n"))
      (dolist (case '((previous-line 1 backward)
                      (next-line -1 backward)
                      (next-line 1 forward)
                      (previous-line -1 forward)))
        (pcase-let ((`(,command ,count ,direction) case))
          (dolist (boundary-error '(nil t))
            (let* ((backward-p (eq direction 'backward))
                   (ems--interactive-fn-name command)
                   (wrapper
                    (if (eq command 'previous-line)
                        #'emacsvox-agent-shell--previous-line-around
                      #'emacsvox-agent-shell--next-line-around))
                   (destination
                    (if backward-p (1- surplus-start) prompt-start)))
              (setq presentations nil)
              (goto-char (if backward-p prompt-start (1- surplus-start)))
              (cl-letf
                  (((symbol-function
                     'emacsvox-agent-shell--present-current-navigation-line)
                    (lambda () (push (point) presentations))))
                (funcall
                 wrapper
                 (lambda (&rest _)
                   (goto-char (if backward-p label-start surplus-start))
                   (when boundary-error
                     (signal (if backward-p 'beginning-of-buffer 'end-of-buffer)
                             nil)))
                 count))
              (should (= (point) destination))
              (should (equal presentations (list destination))))))))))

(ert-deftest emacsvox-agent-shell-chat-navigation-preserves-boundary-errors ()
  "Real limits, unrelated failures, and noninteractive calls must still fail."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (insert "\nResponse\n\n")
    (let ((first-label (make-overlay (point-min) (1+ (point-min))))
          (last-label (make-overlay (1- (point-max)) (point-max))))
      (dolist (overlay (list first-label last-label))
        (overlay-put overlay 'agent-shell-chat--tag 'me-label))
      (dolist (case '((previous-line 1 beginning-of-buffer)
                      (next-line -1 beginning-of-buffer)
                      (next-line 1 end-of-buffer)
                      (previous-line -1 end-of-buffer)))
        (pcase-let ((`(,command ,count ,boundary) case))
          (let ((ems--interactive-fn-name command)
                (wrapper
                 (if (eq command 'previous-line)
                     #'emacsvox-agent-shell--previous-line-around
                   #'emacsvox-agent-shell--next-line-around)))
            (goto-char
             (if (eq boundary 'beginning-of-buffer)
                 (point-min)
               (1- (point-max))))
            (should-error
             (funcall wrapper (lambda (&rest _) (signal boundary nil)) count)
             :type boundary)
            ;; A boundary error without label padding is not ours to recover.
            (goto-char 3)
            (should-error
             (funcall wrapper (lambda (&rest _) (signal boundary nil)) count)
             :type boundary))))
      (goto-char (point-min))
      (let ((ems--interactive-fn-name 'next-line))
        (should-error
         (emacsvox-agent-shell--next-line-around
          (lambda (&rest _) (error "Unrelated motion failure")) 1)
         :type 'error))
      (let ((ems--interactive-fn-name nil))
        (should-error
         (emacsvox-agent-shell--next-line-around
          (lambda (&rest _) (signal 'end-of-buffer nil)) 1)
         :type 'end-of-buffer)))))

(ert-deftest emacsvox-agent-shell-chat-navigation-skips-hidden-marker-row ()
  "One vertical command should cross the hidden prompt marker and speak."
  (skip-unless (require 'agent-shell-chat-mode nil t))
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (setq-local
     agent-shell--state
     '((:agent-config . ((:mode-line-name . "Codex"))))
     agent-shell-chat--labeled t)
    (let (prompt-start question-start question-end marker-start thought-start)
      (setq prompt-start (point))
      (insert
       (propertize
        "Codex> "
        'font-lock-face '(comint-highlight-prompt comint-highlight-prompt)
        'field 'output
        'inhibit-line-move-field-capture t))
      (setq question-start (point))
      (insert "where were we?")
      (setq question-end (point))
      (insert (propertize "\n" 'field 'boundary))
      (setq marker-start (point))
      (insert
       (propertize
        "<shell-maker-end-of-prompt>"
        'field 'output
        'inhibit-line-move-field-capture t
        'invisible t
        'shell-maker--marker t)
       (propertize
        "\n"
        'field 'output
        'inhibit-line-move-field-capture t))
      (setq thought-start (point))
      (insert (propertize "▶ Thought" 'field 'output))
      (agent-shell-chat--relabel)
      (let ((visual-line-mode nil)
            (line-move-visual nil))
        (cl-labels
            ((move-through-marker
              (wrapper direction origin)
              (goto-char origin)
              (let ((ems--interactive-fn-name
                     (if (eq direction 'backward)
                         'previous-line
                       'next-line))
                    result spoken)
                (cl-letf
                    (((symbol-function 'emacsvox-aural-submit)
                      (lambda (text &rest _)
                        (setq spoken
                              (emacsvox-agent-shell--prepare-speech-text
                               text)))))
                  (setq result
                        (funcall
                         wrapper
                         (lambda (&rest _)
                           (goto-char marker-start)
                           'moved)
                         1)))
                (list result (point) spoken))))
          (pcase-let ((`(,result ,destination ,spoken)
                       (move-through-marker
                        #'emacsvox-agent-shell--previous-line-around
                        'backward thought-start)))
            (should (eq result 'moved))
            (should (<= prompt-start destination question-end))
            (should
             (equal
              (substring-no-properties spoken)
              "Me. where were we?")))
          (pcase-let ((`(,result ,destination ,spoken)
                       (move-through-marker
                        #'emacsvox-agent-shell--next-line-around
                        'forward question-start)))
            (should (eq result 'moved))
            (should (= destination thought-start))
            (should
             (equal
              (substring-no-properties spoken)
              "Codex. ▶ Thought"))))))))

(ert-deftest emacsvox-agent-shell-chat-navigation-preserves-prompt-rows ()
  "Skip a repeated Me alias without skipping wrapped or explicit rows."
  (skip-unless (require 'agent-shell-chat-mode nil t))
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (setq-local
     agent-shell--state
     '((:agent-config . ((:mode-line-name . "Codex"))))
     agent-shell-chat--labeled t)
    (insert "Earlier response\n\n")
    (let (prompt-start question-start first-row-end continuation-start
          question-end second-line-start second-line-end alias-point
          marker-start marker-end thought-start thought-end)
      (setq prompt-start (point))
      (insert
       (propertize
        "Codex> " 'font-lock-face
        '(comint-highlight-prompt comint-highlight-prompt) 'field 'output))
      (setq question-start (point))
      (insert "first visual row")
      (setq first-row-end (point))
      (insert " ")
      (setq continuation-start (point))
      (insert "wrapped continuation")
      (setq question-end (point)
            alias-point (+ question-start 5))
      (insert "\n")
      (setq second-line-start (point))
      (insert "explicit second line")
      (setq second-line-end (point))
      (insert "\n")
      (setq marker-start (point))
      (insert
       (propertize
        "<shell-maker-end-of-prompt>"
        'invisible t 'shell-maker--marker t))
      (setq marker-end (point))
      (insert "\n")
      (setq thought-start (point))
      (insert "▶ Thought")
      (setq thought-end (point))
      (agent-shell-chat--relabel)
      (should
       (seq-find
        (lambda (overlay)
          (eq (emacsvox-agent-shell--chat-overlay-tag overlay)
              'me-label))
        (overlays-in (1- prompt-start) (1+ prompt-start))))
      ;; Model the live geometry: the display alias and first content row share
      ;; source bounds, followed by a distinct short continuation and another
      ;; explicit input line before the hidden prompt marker.
      (let ((visual-line-mode t)
            (line-move-visual t))
        (cl-labels
            ((visual-bounds
              (position)
              (cond
               ((<= position first-row-end)
                (cons prompt-start first-row-end))
               ((<= position question-end)
                (cons continuation-start question-end))
               ((<= position second-line-end)
                (cons second-line-start second-line-end))
               ((< position thought-start)
                (cons marker-start marker-end))
               (t
                (cons thought-start thought-end))))
             (move-and-speak
              (wrapper command origin destination)
              (goto-char origin)
              (let ((ems--interactive-fn-name command)
                    spoken)
                (cl-letf
                    (((symbol-function 'emacsvox-aural-submit)
                      (lambda (text &rest _)
                        (setq spoken
                              (substring-no-properties
                               (emacsvox-agent-shell--prepare-speech-text
                                text))))))
                  (should
                   (eq
                    (funcall
                     wrapper
                     (lambda (&rest _)
                       (goto-char destination)
                       'moved)
                     1)
                    'moved)))
                (list (point) spoken))))
          (cl-letf
              (((symbol-function 'beginning-of-visual-line)
                (lambda (&rest _)
                  (goto-char (car (visual-bounds (point))))))
               ((symbol-function 'end-of-visual-line)
                (lambda (&rest _)
                  (goto-char (cdr (visual-bounds (point)))))))
            ;; Down visits the wrapped continuation, explicit line, then agent.
            (should
             (equal
              (move-and-speak
               #'emacsvox-agent-shell--next-line-around
               'next-line prompt-start alias-point)
              (list continuation-start "wrapped continuation")))
            (should
             (equal
              (move-and-speak
               #'emacsvox-agent-shell--next-line-around
               'next-line continuation-start second-line-start)
              (list second-line-start "explicit second line")))
            (should
             (equal
              (move-and-speak
               #'emacsvox-agent-shell--next-line-around
               'next-line second-line-start marker-start)
              (list thought-start "Codex. ▶ Thought")))
            ;; Up returns through the same rows in reverse order.
            (should
             (equal
              (move-and-speak
               #'emacsvox-agent-shell--previous-line-around
               'previous-line thought-start marker-start)
              (list second-line-end "explicit second line")))
            (should
             (equal
              (move-and-speak
               #'emacsvox-agent-shell--previous-line-around
               'previous-line second-line-start question-end)
              (list question-end "wrapped continuation")))
            (should
             (equal
              (move-and-speak
               #'emacsvox-agent-shell--previous-line-around
               'previous-line continuation-start alias-point)
              (list alias-point "Me. first visual row")))))))))

(ert-deftest emacsvox-agent-shell-chat-label-lookup-scales-by-property-run ()
  "Chat label discovery should not inspect every character on long lines."
  (with-temp-buffer
    (insert (make-string 10000 ?x))
    (let ((original-get-text-property
           (symbol-function 'get-text-property))
          (property-reads 0))
      (cl-letf
          (((symbol-function 'get-text-property)
            (lambda (&rest arguments)
              (cl-incf property-reads)
              (apply original-get-text-property arguments))))
        (should-not (emacsvox-agent-shell--chat-label-context-at-point)))
      (should (= property-reads 0)))
    (add-text-properties
     (1- (point-max)) (point-max) '(face agent-shell-prompt))
    (let ((me-overlay (make-overlay (point-min) (point-max)))
          (agent-overlay (make-overlay (point-min) (point-max)))
          (original-get-text-property
           (symbol-function 'get-text-property))
          (property-reads 0))
      (overlay-put me-overlay 'agent-shell-chat--tag 'me-label)
      (overlay-put me-overlay 'before-string "Me> ")
      (overlay-put agent-overlay 'agent-shell-chat--tag 'agent)
      (overlay-put agent-overlay 'before-string "Claude> ")
      (cl-letf
          (((symbol-function 'get-text-property)
            (lambda (&rest arguments)
              (cl-incf property-reads)
              (apply original-get-text-property arguments))))
        (should
         (equal (emacsvox-agent-shell--chat-label-context-at-point)
                '(:category agent-shell-chat-me :text "Me>"))))
      (should (<= property-reads 4)))))

(ert-deftest emacsvox-agent-shell-chat-overlay-identifiers-remain-compatible ()
  "Current tags and legacy categories should share one structural identity."
  (with-temp-buffer
    (insert "overlay")
    (dolist
        (case
         '((agent-shell-chat--tag me me agent-shell-chat-me)
           (agent-shell-chat--tag me-label me-label agent-shell-chat-me)
           (agent-shell-chat--tag me-surplus me-surplus nil)
           (agent-shell-chat--tag me-input me-input nil)
           (agent-shell-chat--tag me-draft me-draft nil)
           (agent-shell-chat--tag agent agent agent-shell-chat-agent)
           (category agent-shell-chat-me me agent-shell-chat-me)
           (category agent-shell-chat-me-label me-label agent-shell-chat-me)
           (category agent-shell-chat-me-surplus me-surplus nil)
           (category agent-shell-chat-me-input me-input nil)
           (category agent-shell-chat-agent agent agent-shell-chat-agent)))
      (pcase-let ((`(,property ,value ,tag ,category) case))
        (let ((overlay (make-overlay (point-min) (point-max))))
          (overlay-put overlay property value)
          (should
           (eq (emacsvox-agent-shell--chat-overlay-tag overlay) tag))
          (should
           (eq (emacsvox-agent-shell--chat-overlay-category overlay)
               category))
          (delete-overlay overlay))))))

(ert-deftest emacsvox-agent-shell-ui-face-voices-are-explicit ()
  "Configured faces should resolve to their declared voice personalities."
  (dolist (entry (append emacsvox-agent-shell--ui-face-voice-map
                         (when (featurep 'agent-shell-annotation)
                           emacsvox-agent-shell--annotation-face-voice-map)))
    (should
     (eq (voice-setup-get-voice-for-face (car entry)) (cadr entry))))
  (dolist (face (append emacsvox-agent-shell--ui-unvoiced-faces
                        (when (featurep 'agent-shell-annotation)
                          emacsvox-agent-shell--annotation-unvoiced-faces)))
    (should-not (voice-setup-get-voice-for-face face))))

(ert-deftest emacsvox-agent-shell-status-faces-have-semantic-contrast ()
  "Rendered status faces should distinguish success, busy, failure and wait."
  (dolist (entry
           '((agent-shell-success . voice-brighten-extra)
             (agent-shell-warning . voice-brighten)
             (agent-shell-error . voice-bolden-and-animate)
             (agent-shell-pending . voice-monotone-extra)))
    (with-temp-buffer
      (insert (propertize "status" 'face (car entry)))
      (goto-char (point-min))
      (should (eq (tts-get-style) (cdr entry))))))

(ert-deftest emacsvox-agent-shell-rendered-plan-speaks-semantic-statuses ()
  "Rendered plan icons should become voiced status words in speech copies."
  (let ((agent-shell-status-kind-label-function
         #'agent-shell--inverse-icon-status-kind-label))
    (with-temp-buffer
      (setq major-mode 'agent-shell-mode)
      (let* ((layout (if (display-graphic-p)
                         " %s  Wait step\n %s  Busy step\n %s  Done step\n %s  Failed step"
                       "[%s] Wait step\n[%s] Busy step\n[%s] Done step\n[%s] Failed step"))
             (rendered
              (agent-shell--format-plan
               '(((status . "pending") (content . "Wait step"))
                 ((status . "in_progress") (content . "Busy step"))
                 ((status . "completed") (content . "Done step"))
                 ((status . "failed") (content . "Failed step")))))
             (spoken
              (emacsvox-agent-shell--prepare-speech-text rendered)))
        (should (equal (substring-no-properties rendered)
                       (format layout "◔" "◔" "✓" "✗")))
        (should (equal (substring-no-properties spoken)
                       (format layout " pending " " in progress " " completed " " failed ")))
        (dolist (status '(("pending" . agent-shell-pending)
                          ("in progress" . agent-shell-warning)
                          ("completed" . agent-shell-success)
                          ("failed" . agent-shell-error)))
          (let ((position (string-match (car status) spoken)))
            (should position)
            (should (emacsvox-agent-shell--face-spec-includes-p
                     (get-text-property position 'font-lock-face spoken) (cdr status)))))))))

(ert-deftest emacsvox-agent-shell-tool-heading-keeps-command-after-status ()
  "A rendered tool heading has no separate voice run for its status separator."
  (dolist (status '(("✓" agent-shell-success "completed") ("✗" agent-shell-error "failed")))
    (with-temp-buffer
      (setq major-mode 'agent-shell-mode)
      (agent-shell-ui-update-fragment
       (agent-shell-ui-make-fragment-model
        :namespace-id "speech-test" :block-id "command"
        :label-left (concat (propertize (car status) 'font-lock-face (cadr status))
                            " " (propertize "Command" 'font-lock-face 'agent-shell-section-heading))
        :label-right "list sample files" :body "Tool output"))
      (goto-char (point-min))
      (search-forward (car status))
      (let* ((row (buffer-substring (line-beginning-position) (line-end-position)))
             (spoken (emacsvox-agent-shell--prepare-speech-text row))
             (word (nth 2 status)))
        (should (string-match (concat word " Command +list sample files") spoken))
        (should (eq (get-text-property (+ (match-beginning 0) (length word)) 'font-lock-face spoken)
                    (cadr status)))
        (should (string-match-p (concat (car status) " Command") row))))))

(ert-deftest emacsvox-agent-shell-status-speech-is-scoped-and-customizable ()
  "Only faced status icons should use the customizable semantic label."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (let* ((emacsvox-agent-shell-status-speech-labels
            '((pending . "waiting")))
           (rendered
            (concat
             (propertize "…" 'font-lock-face 'agent-shell-pending)
             " ordinary …"))
           (spoken
            (emacsvox-agent-shell--prepare-speech-text rendered)))
      (should (equal (substring-no-properties spoken)
                     " waiting  ordinary …"))
      (should (equal (substring-no-properties rendered)
                     "… ordinary …")))))

(ert-deftest emacsvox-agent-shell-diff-headings-preserve-content ()
  "Real diff rendering speaks filenames and preserves literal boxes in code."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (let* ((literal (concat "╭──────╮\n│ code │\n╰──────╯\n"))
           (body (agent-shell--format-diffs-as-text
                  (list (list (cons :file "src/example.el")
                              (cons :old "old\n") (cons :new literal)))))
           (before (copy-sequence body))
           (spoken (emacsvox-agent-shell--prepare-speech-text body)))
      (should (string-prefix-p "File: src/example.el\n\n@@" spoken))
      (should (string-match-p (regexp-quote "+│ code │") spoken))
      (should (equal-including-properties before body))
      (should (equal-including-properties
               spoken (emacsvox-agent-shell--prepare-speech-text spoken)))
      (insert body)
      (should (equal (emacsvox-agent-shell--visible-block-text (point-min) (point-max))
                     (string-trim (substring-no-properties spoken))))
      ;; Character review and source copying keep the original border glyphs.
      (goto-char (point-min))
      (should (eq (char-after) ?╭))
      (should (equal (buffer-substring-no-properties (point-min) (point-max))
                     (substring-no-properties body)))
      (should (eq (emacsvox-agent-shell--prepare-speech-text literal) literal)))))

(ert-deftest emacsvox-agent-shell-diff-headings-recognize-existing-fragments ()
  "Existing fragments need a frozen diff, and marking preserves buffer state."
  (dolist (kind '(diff ordinary source))
    (with-temp-buffer
      (let ((body (agent-shell--format-diffs-as-text
                   '(((:file . "src/example.el") (:old . "old\n") (:new . "new\n"))))))
        ;; Simulate a fragment rendered before speech support was enabled.
        (remove-text-properties 0 (length body)
                                '(emacsvox-agent-shell-diff-heading nil) body)
        (when (eq kind 'ordinary)
          (remove-text-properties 0 (length body) '(agent-shell-markdown-frozen nil) body))
        (when (eq kind 'source)
          (put-text-property 0 (length body) 'agent-shell-markdown-source-block-body t body))
        (agent-shell-ui-update-fragment
         (agent-shell-ui-make-fragment-model
          :namespace-id "diff" :block-id "edit" :label-left "Editing files" :body body)
         :expanded t)
        (setq major-mode 'agent-shell-mode)
        (set-buffer-modified-p nil)
        (let ((before (buffer-substring-no-properties (point-min) (point-max)))
              (origin (point)) (undo buffer-undo-list))
          (emacsvox-agent-shell--mark-existing-diff-headings)
          (should (= (point) origin))
          (should-not (buffer-modified-p))
          (should (eq undo buffer-undo-list))
          (should (equal before (buffer-substring-no-properties (point-min) (point-max)))))
        (let ((spoken (emacsvox-agent-shell--prepare-speech-text (buffer-string))))
          (if (eq kind 'diff)
              (progn
                (should (string-match-p "File: src/example.el" spoken))
                (should-not (string-match-p "[╭╰│─]" spoken)))
            (should (string-match-p "╭" spoken))))))))

(ert-deftest emacsvox-agent-shell-diff-headings-graphical-navigation ()
  "Real visual arrows skip generated borders and speak the filename once."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "Before\n" (agent-shell--diff-box "src/example.el") "\nAfter\n")
      (setq major-mode 'agent-shell-mode
            line-move-visual t truncate-lines nil)
      (use-local-map agent-shell-mode-map)
      (setq-local emacsvox-aural-source-transform-function
                  #'emacsvox-agent-shell--prepare-speech-text)
      (emacsvox-agent-shell--vertical-toggle-hint-setup)
      (unwind-protect
          (dolist (direction '(forward backward))
            (goto-char (point-min))
            (when (eq direction 'backward)
              (search-forward "After") (beginning-of-line))
            (redisplay t)
            (let (spoken)
              (cl-letf (((symbol-function 'tts-speak)
                         (lambda (text) (push (substring-no-properties text) spoken)))
                        ((symbol-function 'tts-stop) #'ignore)
                        ((symbol-function 'emacsvox-icon) #'ignore))
                (emacsvox-agent-shell-test--heading-arrow
                 (if (eq direction 'forward) "<down>" "<up>")))
              (should (equal spoken '("File: src/example.el")))
              (should (string-match-p "│ src/example.el │"
                                      (buffer-substring-no-properties
                                       (line-beginning-position) (line-end-position))))
              (redisplay t)
              (setq spoken nil)
              (cl-letf (((symbol-function 'tts-speak)
                         (lambda (text) (push (substring-no-properties text) spoken)))
                        ((symbol-function 'tts-stop) #'ignore)
                        ((symbol-function 'emacsvox-icon) #'ignore))
                (emacsvox-agent-shell-test--heading-arrow
                 (if (eq direction 'forward) "<down>" "<up>")))
              (should (equal spoken (list (if (eq direction 'forward) "After" "Before"))))))
        (emacsvox-agent-shell--vertical-toggle-hint-cleanup)))))

(ert-deftest emacsvox-agent-shell-speech-omits-fragment-visual-chrome ()
  "Line speech should omit fold and thought icons without changing source."
  (with-temp-buffer
    (let ((label
           (concat
            "✶ "
            (propertize
             "Thinking" 'font-lock-face 'agent-shell-section-heading))))
      (agent-shell-ui-update-fragment
       (agent-shell-ui-make-fragment-model
        :namespace-id "1" :block-id "1-agent_thought_chunk"
       :label-left label :body "Reasoning")
       :expanded nil)
      (setq major-mode 'agent-shell-mode)
      (goto-char (point-min))
      (search-forward "Thinking")
      (goto-char (match-beginning 0))
      (let* ((source
              (buffer-substring
               (line-beginning-position) (line-end-position)))
             (spoken (emacsvox-agent-shell--prepare-speech-text source)))
        (should (equal (substring-no-properties source) "▶ ✶ Thinking"))
        (should (equal (substring-no-properties spoken) "Thinking"))
        (should
         (eq
          (get-text-property 0 'font-lock-face spoken)
          'agent-shell-section-heading))
        (should (string-match-p "[▶✶]" source))
        (should-not (string-match-p "[▶✶]" spoken))))))

(ert-deftest emacsvox-agent-shell-speech-omits-source-copy-chrome ()
  "Continuous line speech should not send the source copy glyph to TTS."
  (emacsvox-agent-shell-test--with-rendered-source-blocks
    (setq major-mode 'agent-shell-mode)
    (goto-char (point-min))
    (search-forward "⧉")
    (let* ((source
            (buffer-substring
             (line-beginning-position) (line-end-position)))
           (spoken (emacsvox-agent-shell--prepare-speech-text source)))
      (should (string-match-p "⧉" source))
      (should-not (string-match-p "⧉" spoken))
      (should (equal (string-trim (substring-no-properties spoken))
                     "elisp")))))

(defconst emacsvox-agent-shell-test--diagram
  "Emacspeak
    │
    ▼
win-hybrid-ss.exe
    │
    ├── NVDA Controller Client DLL
    │       │
    │       ▼
    │      NVDA
    │       └── Selected synthesiser
    │           ├── Open JTalk
    │           ├── eSpeak NG
    │           └── Other NVDA synthesisers
    │
    └── Windows SAPI5 (fallback)"
  "A pipeline with an open outer branch, a nested flow and a fallback.")

(defun emacsvox-agent-shell-test--diagram-setup (mode)
  "Activate the usual speech settings for a temporary transcript in MODE."
  (if (eq mode 'agent-shell-mode)
      (progn
        (setq major-mode mode)
        (use-local-map agent-shell-mode-map)
        (setq-local agent-shell--state
                    (list (cons :buffer (current-buffer))
                          (cons :event-subscriptions nil)
                          (cons :agent-config '((:mode-line-name . "Codex")))))
        (emacsvox-agent-shell--buffer-setup))
    ;; Only the header needs a running session.
    (require 'agent-shell-viewport)
    (cl-letf (((symbol-function 'agent-shell-viewport--update-header) #'ignore))
      (agent-shell-viewport-view-mode))))

(ert-deftest emacsvox-agent-shell-diagram-viewport-lifecycle ()
  "Transform view speech, restore local settings and leave editors alone."
  (dolist (mode '(agent-shell-viewport-view-mode agent-shell-viewport-edit-mode))
    (with-temp-buffer
      (setq major-mode mode)
      (setq-local emacsvox-aural-source-transform-function #'identity)
      (dotimes (_ 2) (emacsvox-agent-shell--table-navigation-setup))
      (should (eq emacsvox-aural-source-transform-function
                  (if (eq mode 'agent-shell-viewport-view-mode)
                      #'emacsvox-agent-shell--prepare-speech-text
                    #'identity)))
      (emacsvox-agent-shell--table-navigation-cleanup)
      (should (eq emacsvox-aural-source-transform-function #'identity))
      (emacsvox-agent-shell--table-navigation-setup)
      (setq-local emacsvox-aural-source-transform-function #'ignore)
      (emacsvox-agent-shell--table-navigation-cleanup)
      (should (eq emacsvox-aural-source-transform-function #'ignore)))))

(ert-deftest emacsvox-agent-shell-diagram-reading-and-copy ()
  "Read the connections once and preserve the original drawing on copy."
  (dolist (mode '(agent-shell-mode agent-shell-viewport-view-mode))
    (with-temp-buffer
      (let* ((body emacsvox-agent-shell-test--diagram)
             (markdown (concat "```text\n" body "\n```\n"))
             (kill-ring nil) (kill-ring-yank-pointer nil))
        (insert (agent-shell-markdown-convert markdown))
        (emacsvox-agent-shell-test--diagram-setup mode)
        (goto-char (point-min))
        (search-forward "Open JTalk")
        (let ((source (buffer-string)) (origin (point)) block-speech)
          (cl-letf (((symbol-function 'tts-stop) #'ignore)
                    ((symbol-function 'emacsvox-icon) #'ignore)
                    ((symbol-function 'tts-speak) (lambda (text) (setq block-speech text))))
            (emacsvox-agent-shell-speak-source-block))
          (dolist (speech (list (emacsvox-agent-shell--prepare-speech-text source)
                                (emacsvox-agent-shell--visible-block-text (point-min) (point-max))
                                block-speech))
            (should-not (string-match-p "[│├└─▼]" speech))
            (should (string-search "Flows to NVDA" speech))
            (should (string-search "Branch 1 of 3. Open JTalk" speech))
            (should (string-search (concat "Returning to win-hybrid-ss.exe. Branch 2 of 2. "
                                           "Windows SAPI5 (fallback)") speech))
            (should-not (string-search "(fallback)End" speech))
            (should (= 1 (1- (length (split-string speech "Returning to"))))))
          (emacsvox-agent-shell-test--capture-events (emacsvox-agent-shell-copy-source-block))
          (should (equal (current-kill 0) body))
          (should (equal-including-properties source (buffer-string)))
          (should (= origin (point))))))))

(ert-deftest emacsvox-agent-shell-diagram-completed-answer ()
  "A completed diagram retains its structure through both response readers."
  (with-temp-buffer
    (emacsvox-agent-shell-test--diagram-setup 'agent-shell-mode)
    (setq-local emacsvox-comint-autospeak t
                emacsvox-agent-shell-signal-processing nil
                emacsvox-agent-shell-speech-level 'response
                agent-shell-section-functions '(emacsvox-agent-shell--record-response-section))
    (let ((emacsvox-aural-session-rules
           '((:id diagram-test :match (:role tree-indicator :event diagram-flow)
              :render (:before (:append ((:id flow :kind cue :cue right)))))))
          speeches)
      (cl-letf (((symbol-function 'tts-stop) #'ignore)
                ((symbol-function 'emacsvox-icon) #'ignore)
                ((symbol-function 'tts-speak)
                 (lambda (text) (push text speeches))))
        (emacsvox-agent-shell--handle-lifecycle-event '((:event . input-submitted)))
        (emacsvox-agent-shell-test--render-response-section
         :namespace-id "diagram" :block-id "1-agent_message_chunk"
         :body "```\nInput\n  │\n  ▼\nProcess\n  │\n  ▼\nOutput\n```\n")
        (emacsvox-agent-shell--handle-lifecycle-event
         '((:event . turn-complete) (:data (:stop-reason . "end_turn"))))
        (should (= 1 (length speeches)))
        (emacsvox-agent-shell-speak-last-response)
        (should (= 2 (length speeches)))
        (dolist (speech speeches)
          (should (string-match-p "Pipeline, 3 stages\\. Input\nFlows to Process\nFlows to Output" speech))
          (should-not (string-match-p "[│▼⧉]" speech))
          (should (string-suffix-p "Output\nEnd of pipeline." (string-trim-right speech)))
          (dolist (target '("Flows to Process" "Flows to Output"))
            (let ((plan (emacsvox-aural-concrete-plan-at (string-search target speech) speech)))
              (should (eq 'right (emacsvox-aural-concrete-action-cue
                                  (car (emacsvox-aural-concrete-plan-before plan)))))))
          (let ((steps (cl-loop for plan in (emacsvox-aural--submission-plans-in speech)
                                append (mapcar #'emacsvox-aural-concrete-action-cue
                                               (emacsvox-aural-concrete-plan-before plan)))))
            (should (= 2 (cl-count 'right steps)))))
        (emacsvox-agent-shell-speak-response-overview)
        (should (string-search "1 diagram" (car speeches)))
        (should-not (string-match-p "[│▼⧉]" (car speeches)))
        (should (string-search "▼" emacsvox-agent-shell--last-completed-answer))))))

(ert-deftest emacsvox-agent-shell-diagram-explicit-connector-review ()
  "Read a drawing row reached by search and inspect its original character."
  (with-temp-buffer
    (emacsvox-agent-shell-test--diagram-setup 'agent-shell-mode)
    (insert (agent-shell-markdown-convert "```text\nStart\n │\n ▼\nFinish\n```\n"))
    (goto-char (point-min))
    (let (spoken)
      (cl-letf (((symbol-function 'tts-speak)
                 (lambda (text &rest _) (setq spoken (string-trim (substring-no-properties text)))))
                ((symbol-function 'emacsvox-icon) #'ignore)
                ((symbol-function 'tts-stop) #'ignore))
        (search-forward "│")
        (call-interactively #'emacsvox-speak-line)
        (should (equal "Vertical connector." spoken))
        (search-forward "▼")
        (backward-char)
        (call-interactively #'emacsvox-speak-line)
        (should (equal "Down arrow." spoken))
        (call-interactively #'emacsvox-speak-char)
        (should (equal (char-after) ?▼))
        (should (string-match-p "triangle" spoken))))))

(ert-deftest emacsvox-agent-shell-diagram-split-preview ()
  "Splitting one stage across bounded speech spans never repeats an arrow."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (insert (agent-shell-markdown-convert
             (concat "```text\nStart\n↓\n" (make-string 4100 ?x) "\n↓\nFinish\n```\n")))
    (let* ((bounds (cons (point-min) (point-max)))
           (emacsvox-agent-shell-block-navigation-max-characters 5000)
           (bounded (emacsvox-agent-shell--block-navigation-body-text bounds))
           (emacsvox-agent-shell-block-navigation-max-characters nil)
           (complete (emacsvox-agent-shell--block-navigation-body-text bounds)))
      (should (equal bounded complete))
      (should (= 2 (1- (length (split-string bounded "Flows to")))))
      (should-not (string-search "↓" bounded)))))

(ert-deftest emacsvox-agent-shell-diagram-complete-text-panels-only ()
  "Do not interpret source code, prose, unclosed panels or broken diagrams."
  (dolist (markdown '("```python\nA\n│\n▼\nB\n```\n" "A\n│\n▼\nB\n"
                      "```text\nA\n│\n▼\nB\n" "```\nA\n│\n▼\nB\n├── C\n```\n"))
    (with-temp-buffer
      (setq major-mode 'agent-shell-mode)
      (let ((rendered (agent-shell-markdown-convert markdown)))
        (should (string-search "▼" (emacsvox-agent-shell--prepare-speech-text rendered)))
        (should-not (text-property-not-all
                     0 (length rendered) 'emacsvox-text-tree-id nil rendered))))))

(ert-deftest emacsvox-agent-shell-diagram-joins-tree-navigation ()
  "Jump between drawings and find the correct stage above nested branches."
  (with-temp-buffer
    (emacsvox-agent-shell-test--diagram-setup 'agent-shell-mode)
    (insert (agent-shell-markdown-convert
             (concat "Before\n\n```text\nA\n↓\nB\n\n" emacsvox-agent-shell-test--diagram "\n```\n")))
    (goto-char (point-min))
    (let (speech)
      (cl-letf (((symbol-function 'tts-speak)
                 (lambda (text) (setq speech (string-trim (substring-no-properties text)))))
                ((symbol-function 'tts-stop) #'ignore)
                ((symbol-function 'set-transient-map) #'ignore))
        (emacsvox-agent-shell-next-tree)
        (should (equal speech "Pipeline, 2 stages. A"))
        (emacsvox-agent-shell-repeat-next-block)
        (should (equal speech "End of pipeline. Diagram. Emacspeak"))
        (search-forward "Windows SAPI5")
        (emacsvox-agent-shell-tree-parent)
        (should (looking-at "win-hybrid-ss.exe"))
        (search-forward "Open JTalk")
        (emacsvox-agent-shell-tree-parent)
        (should (string-search "Selected synthesiser" speech))
        (emacsvox-agent-shell-tree-parent)
        (should (equal "Back to NVDA" speech))))))

(ert-deftest emacsvox-agent-shell-diagram-hidden-label ()
  "A snapshot must not expose a hidden part of another stage."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (insert (agent-shell-markdown-convert "```\nFirst\n↓\nSecond stage\n```\n"))
    (goto-char (point-min))
    (search-forward "Second")
    (overlay-put (make-overlay (point) (pos-eol)) 'invisible t)
    (search-backward "First")
    (should-error (emacsvox-agent-shell-explore-diagram) :type 'user-error)))

(ert-deftest emacsvox-agent-shell-diagram-explorer-respects-muted-branches ()
  "A snapshot keeps the drawing readable without voicing a muted branch."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert (agent-shell-markdown-convert
               (concat "```text\n"
                       (string-replace "win-hybrid-ss.exe" "Muted"
                                       emacsvox-agent-shell-test--diagram)
                       "\n```\n")))
      (emacsvox-agent-shell-test--diagram-setup 'agent-shell-mode)
      (emacsvox-agent-shell-test--mark-words)
      (goto-char (point-min))
      (search-forward "Open JTalk")
      (let ((voice-lock-mode t))
        (emacsvox-agent-shell-test--capture-events (emacsvox-agent-shell-explore-diagram))
        (should (derived-mode-p 'emacsvox-agent-shell-diagram-mode))
        (unwind-protect
            (let ((wire (car (emacsvox-test--command-output (key-binding "p")))))
              (should (string-search "Muted" (buffer-string)))
              (should (string-search "Emacspeak" wire))
              (should (string-search "Open JTalk" wire))
              (should-not (string-search "Muted" wire)))
          (kill-buffer (current-buffer)))))))

(ert-deftest emacsvox-agent-shell-diagram-explorer ()
  "Explore a snapshot, follow both branches and return to unchanged input."
  (dolist (mode '(agent-shell-mode agent-shell-viewport-view-mode))
    (save-window-excursion
      (with-temp-buffer
        (insert (agent-shell-markdown-convert
                 (concat "```text\n" emacsvox-agent-shell-test--diagram "\n```\n")))
        (insert "draft")
        (emacsvox-agent-shell-test--diagram-setup mode)
        (switch-to-buffer (current-buffer))
        (should-error (emacsvox-agent-shell-explore-diagram) :type 'user-error)
        (goto-char (point-min))
        (search-forward "Open JTalk")
        (let ((source (current-buffer)) (position (point)) (original (buffer-string))
              (keys (mapcar #'key-binding '("p" "s" "q" "]"))) speech viewer)
          (cl-letf (((symbol-function 'tts-stop) #'ignore)
                    ((symbol-function 'tts-speak)
                     (lambda (text) (setq speech (substring-no-properties text)))))
            (unwind-protect
                (progn
                  (emacsvox-agent-shell-explore-diagram)
                  (should (derived-mode-p 'emacsvox-agent-shell-diagram-mode))
                  (setq viewer (current-buffer))
                  (should buffer-read-only)
                  (should (looking-at "Open JTalk"))
                  (should-not (string-match-p "[├└│▼]" (buffer-string)))
                  (dolist (step '(("p" . "Emacspeak, win-hybrid-ss.exe, NVDA Controller Client DLL, NVDA, Selected synthesiser, Open JTalk")
                                  ("]" . "Branch 2 of 3. eSpeak NG")
                                  ("[" . "Branch 1 of 3. Open JTalk")
                                  ("<left>" . "Back to Selected synthesiser")
                                  ("<right>" . "Branch 1 of 3. Open JTalk")
                                  ("<home>" . "Emacspeak")
                                  ("<down>" . "Flows to win-hybrid-ss.exe")
                                  ("<right>" . "Branch 1 of 2. NVDA Controller Client DLL")
                                  ("]" . "Branch 2 of 2. Windows SAPI5 (fallback)")
                                  ("SPC" . "Windows SAPI5 (fallback)")
                                  ("<up>" . "Back under Selected synthesiser. Branch 3 of 3. Other NVDA synthesisers")
                                  ("<down>" . "Returning to win-hybrid-ss.exe. Branch 2 of 2. Windows SAPI5 (fallback)")
                                  ("s" . "Diagram, 9 items. 2 branch points. Starts at Emacspeak.")))
                    (execute-kbd-macro (kbd (car step)))
                    (should (equal (cdr step) speech)))
                  (execute-kbd-macro (kbd "q"))
                  (should-not (buffer-live-p viewer))
                  (should (eq source (current-buffer)))
                  (should (= position (point)))
                  (should (equal-including-properties original (buffer-string)))
                  (should (equal keys (mapcar #'key-binding '("p" "s" "q" "]")))))
              (when (buffer-live-p viewer) (kill-buffer viewer)))))))))

(ert-deftest emacsvox-agent-shell-diagram-graphical-motion ()
  "Skip drawing rows in both directions and say each destination once."
  (skip-unless (display-graphic-p))
  (dolist (mode '(agent-shell-mode agent-shell-viewport-view-mode))
    (save-window-excursion
      (with-temp-buffer
        (insert (agent-shell-markdown-convert
                 "```plaintext\nInput\n    │\n    ▼\nProcess\n    │\n    ▼\nOutput\n\nAfter\n```\n"))
        (emacsvox-agent-shell-test--diagram-setup mode)
        (visual-line-mode 1)
        (switch-to-buffer (current-buffer))
        (goto-char (point-min))
        (search-forward "Input")
        (forward-line -1)
        (redisplay t)
        (dolist (step '(("<down>" . "Pipeline, 3 stages. Input")
                        ("<down>" . "Flows to Process")
                        ("<down>" . "Flows to Output")
                        ("<up>" . "Back to Process")
                        ("<up>" . "Back to Input")
                        ("<down>" . "Flows to Process")
                        ("<down>" . "Flows to Output")
                        ("<down>" . "End of pipeline.")
                        ("<down>" . "After")))
          (let (speech)
            (cl-letf (((symbol-function 'tts-speak)
                       (lambda (text) (push (string-trim (substring-no-properties text)) speech)))
                      ((symbol-function 'emacsvox-icon) #'ignore))
              (execute-kbd-macro (kbd (car step))))
            (should (equal speech (list (cdr step))))))))))

(ert-deftest emacsvox-agent-shell-tree-speech-keeps-source-and-depth ()
  "Completed text trees speak labels, including when copied into a viewport."
  (dolist (language '("text" "plaintext" ""))
    (let* ((body "Finance\n├─ Cash forecast\n│  ├─ Overview\n│  └─ Payments\n└─ Checks [permission-dependent]\n\nUtilities\n├─ Settings\n└─ Search\n")
           (markdown (concat "```" language "\n" body "```\n"))
           (rendered (agent-shell-markdown-convert markdown)))
      (with-temp-buffer
        (setq major-mode 'agent-shell-viewport-view-mode)
        (insert rendered)
        (goto-char (point-min))
        (search-forward "│  └─ ")
        (should (= 2 (get-text-property (point) 'emacsvox-text-tree-depth)))
        (let ((line (buffer-substring (line-beginning-position) (line-end-position))))
          (should (equal "Tree. Level 2. Payments" (substring-no-properties
                                     (emacsvox-agent-shell--prepare-speech-text line)))))
        (let ((spoken (emacsvox-agent-shell--prepare-speech-text (buffer-string))))
          (should-not (string-match-p "[├└│─]" spoken))
          (should-not (string-match-p
                       "[├└│─]"
                       (emacsvox-agent-shell--visible-block-text (point-min) (point-max))))
          (should (string-match-p
                   "Tree\\. Finance\nLevel 1\\. Cash forecast\nLevel 2\\. Overview"
                   (emacsvox-agent-shell--visible-block-text (point-min) (point-max))))
          (should (string-match-p "Checks \\[permission-dependent\\]" spoken)))
        (let ((body (emacsvox-agent-shell--block-navigation-body-text
                     (emacsvox-agent-shell--visible-block-text (point-min) (point-max)))))
          (should (text-property-not-all 0 (length body) 'emacsvox-aural-facts nil body))
          (should-not (text-property-not-all 0 (length body) 'emacsvox-text-tree-id nil body)))
        (should (equal (buffer-substring-no-properties (point-min) (point-max))
                       (substring-no-properties rendered)))
        (should (string-match-p (regexp-quote body)
                               (agent-shell-markdown-reconstruct (point-min) (point-max))))))))

(ert-deftest emacsvox-agent-shell-tree-identity-survives-fragment-replacement ()
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (let* ((agent-shell-section-functions nil)
           (emacsvox-agent-shell--line-navigation-speech-p t)
           (tree "Root\n├─ Same\n└─ Peer")
           (body (concat "```text\n" tree "\n\n" tree "\n```\n\n```text\n" tree "\n```\n")))
      (cl-labels ((render (id content)
                    (emacsvox-agent-shell-test--render-response-section
                     :namespace-id "turn" :block-id id :body content))
                  (select (count)
                    (goto-char (point-min))
                    (search-forward "Peer" nil nil count)
                    (beginning-of-line)
                    (get-text-property (point) 'emacsvox-text-tree-id))
                  (read-node ()
                    (substring-no-properties
                     (emacsvox-agent-shell--prepare-speech-text
                      (buffer-substring (line-beginning-position) (line-end-position))))))
        (render "first" body)
        (let ((ids (mapcar #'select '(1 2 3))))
          (should (= 3 (length (delete-dups (copy-sequence ids)))))
          (should (equal (read-node) "Tree. Level 1. Peer"))
          (render "first" (concat "New introduction\n\n" body "\nNew prose."))
          (should (equal ids (mapcar #'select '(1 2 3))))
          (should (equal (read-node) "Peer"))
          (render "second" body)
          (should-not (member (select 4) ids))
          (should (equal (read-node) "End of tree. Tree. Level 1. Peer")))))))

(ert-deftest emacsvox-agent-shell-tree-parent-follows-the-selected-branch ()
  (dolist (mode '(agent-shell-mode agent-shell-viewport-view-mode))
    (with-temp-buffer
      (setq major-mode mode)
      (insert (agent-shell-markdown-convert
               (concat "```text\nRoot\n├─ Personal\n│  └─ Overview\n"
                       "└─ Shared\n   └─ Overview\n```\n\nProse\n")))
      (let ((original (buffer-string)) spoken)
        (cl-letf (((symbol-function 'tts-stop) #'ignore)
                  ((symbol-function 'emacsvox-agent-shell--submit-text-feedback)
                   (lambda (text &rest _)
                     (setq spoken (substring-no-properties
                                   (emacsvox-agent-shell--prepare-speech-text text))))))
          (dolist (branch '("Personal" "Shared"))
            (goto-char (point-min))
            (search-forward branch)
            (search-forward "Overview")
            (call-interactively #'emacsvox-agent-shell-tree-parent)
            (should (string-suffix-p branch spoken))
            (should (= (get-text-property (point) 'emacsvox-text-tree-depth) 1))
            (emacsvox-agent-shell-tree-parent)
            (let ((origin (point)))
              (should (looking-at "Root"))
              (should-error (emacsvox-agent-shell-tree-parent) :type 'user-error)
              (should (= origin (point)))))
          (goto-char (point-max))
          (should-error (emacsvox-agent-shell-tree-parent) :type 'user-error)
          (should (equal (buffer-string) original)))))))

(ert-deftest emacsvox-agent-shell-tree-line-level-feedback ()
  "Line preparation tracks depth while independent reading starts at entry."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (let* ((rendered (agent-shell-markdown-convert
                      "```text\nFinance\n├─ Cash\n│  ├─ Receipts\n│  └─ Payments\n└─ Planning\n\nUtilities: unchanged\n```\n"))
           (emacsvox-agent-shell--line-navigation-speech-p t))
      (insert rendered)
      (goto-char (point-min))
      (search-forward "Finance")
      (beginning-of-line)
      (dolist (expected '("Tree. Finance" "Level 1. Cash" "Level 2. Receipts"
                          "Payments" "Level 1. Planning"))
        (should (equal expected
                       (substring-no-properties
                        (emacsvox-agent-shell--prepare-speech-text
                         (buffer-substring (line-beginning-position) (line-end-position))))))
        (forward-line 1))
      (emacsvox-agent-shell--prepare-speech-text "Outside")
      (forward-line -2)
      (should (equal "Tree. Level 2. Payments"
                     (substring-no-properties
                      (emacsvox-agent-shell--prepare-speech-text
                       (buffer-substring (line-beginning-position) (line-end-position)))))))))

(ert-deftest emacsvox-agent-shell-tree-graphical-level-feedback ()
  "Real arrow navigation announces tree entry and depth in both directions."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (setq major-mode 'agent-shell-mode)
      (setq-local agent-shell--state
                  '((:agent-config . ((:mode-line-name . "Codex")))))
      (setq-local emacsvox-aural-source-transform-function
                  #'emacsvox-agent-shell--prepare-speech-text)
      (insert (agent-shell-markdown-convert
               "```text\nFinance\n├─ Cash\n│  ├─ Receipts\n│  └─ Payments\n└─ Planning\n\nUtilities: unchanged\n```\n"))
      (visual-line-mode 1)
      (switch-to-buffer (current-buffer))
      (goto-char (point-min))
      (search-forward "Finance")
      (beginning-of-line)
      (forward-line -1)
      (redisplay t)
      (dolist (step '(("<down>" . "Tree. Finance")
                      ("<down>" . "Level 1. Cash")
                      ("<down>" . "Level 2. Receipts")
                      ("<down>" . "Payments")
                      ("<down>" . "Level 1. Planning")
                      ("<down>" . "End of tree.")
                      ("<down>" . "Utilities: unchanged")
                      ("<up>" . nil)
                      ("<up>" . "Tree. Level 1. Planning")
                      ("<up>" . "Level 2. Payments")))
        (let (speech)
          (cl-letf (((symbol-function 'tts-speak)
                     (lambda (text) (push (string-trim (substring-no-properties text)) speech)))
                    ((symbol-function 'emacsvox-icon) #'ignore))
            (execute-kbd-macro (kbd (car step))))
          (should (equal speech (and (cdr step) (list (cdr step))))))))))

(ert-deftest emacsvox-agent-shell-tree-navigation-and-repeat ()
  "Tree selection, inferred brackets and explicit commands share cached roots."
  (dolist (mode '(agent-shell-mode agent-shell-viewport-view-mode))
    (with-temp-buffer
      (setq major-mode mode)
      (setq-local emacsvox-aural-source-transform-function
                  #'emacsvox-agent-shell--prepare-speech-text)
      (insert (agent-shell-markdown-convert
               "Before\n```text\nFirst\n├─ One\n└─ Two\n\nSecond\n├─ Three\n└─ Four\n```\n\n# After"))
      (let* ((locations (emacsvox-agent-shell--tree-locations))
             (first (plist-get (car locations) :position))
             (second (plist-get (cadr locations) :position))
             speech)
        (should (= 2 (length locations)))
        (should (equal '(tree tree)
                       (mapcar (lambda (item) (plist-get item :type)) locations)))
        (goto-char (point-min))
        (cl-letf (((symbol-function 'tts-speak)
                   (lambda (text) (push (string-trim (substring-no-properties text)) speech)))
                  ((symbol-function 'tts-stop) #'ignore)
                  ((symbol-function 'set-transient-map) #'ignore)
                  ((symbol-function 'completing-read) (lambda (&rest _) "Tree")))
          (call-interactively #'emacsvox-agent-shell-next-block-of-type)
          (should (= (point) first))
          (should (eq emacsvox-agent-shell--block-navigation-type 'tree))
          (should (equal (car speech) "Tree. First"))
          (forward-line 1)
          (should (eq 'tree (plist-get
                            (emacsvox-agent-shell--block-location-at-point) :type)))
          (emacsvox-agent-shell-next-block-at-point)
          (should (= (point) second))
          (should (equal (car speech) "End of tree. Tree. Second"))
          (emacsvox-agent-shell-repeat-previous-block)
          (should (= (point) first))
          (emacsvox-agent-shell-next-tree)
          (should (= (point) second))
          (emacsvox-agent-shell-previous-tree)
          (should (= (point) first))
          (emacsvox-agent-shell-next-heading)
          (should (string-match-p "End of tree\\. After" (car speech)))
          (should-not emacsvox-agent-shell--tree-speech-context))))))

(ert-deftest emacsvox-agent-shell-tree-blank-exit-shares-transaction ()
  "Leaving onto a blank line preserves its actions in a single exit submission."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (insert "\n")
    (goto-char (point-min))
    (setq emacsvox-agent-shell--tree-speech-context '(tree-id . 1))
    (let (submissions)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest options) (push (cons text options) submissions))))
        (emacsvox-agent-shell--call-with-vertical-block-entry
         (lambda ()
           (emacsvox-aural-submit-actions
            :facts '(:line-condition blank)
            :compatibility-actions '(blank-action))) nil))
      (should (= 1 (length submissions)))
      (should (equal "End of tree. " (caar submissions)))
      (should (equal '(blank-action)
                     (plist-get (cdar submissions) :compatibility-actions)))
      (should-not emacsvox-agent-shell--tree-speech-context))))

(ert-deftest emacsvox-agent-shell-tree-customized-indicators ()
  "Each tree event can replace its speech with a cue without silencing labels."
  (dolist (event '(tree-entered tree-exited tree-level-changed))
    (dolist (action '((:id sound :kind cue :cue open-object)
                      (:id sound :kind tone :pitch 440 :duration 60)))
      (let* ((emacsvox-aural-user-rules nil)
             (emacsvox-aural-buffer-rules nil)
             (emacsvox-aural-session-rules
              `((:id tree-test :match (:event ,event)
                     :render (:content (:speak nil)
                                       :before (:append (,action))))))
             (text (concat (emacsvox-text-tree--indicator event "Indicator. " 2) "Item"))
             (prepared (emacsvox-aural-prepare-text
                        text nil (emacsvox-aural-capture-context 'agent-shell 'navigation)))
             (plans (emacsvox-aural--submission-plans-in prepared)))
        (should (= 2 (length plans)))
        (let ((indicator (car plans)) (item (cadr plans)))
          (should-not (emacsvox-aural-concrete-content-speak
                       (emacsvox-aural-concrete-plan-content indicator)))
          (should (eq (plist-get action :kind)
                      (emacsvox-aural-concrete-action-kind
                       (car (emacsvox-aural-concrete-plan-before indicator)))))
          (should (emacsvox-aural-concrete-content-speak
                   (emacsvox-aural-concrete-plan-content item)))
          (should-not (emacsvox-aural-concrete-plan-before item)))))))

(ert-deftest emacsvox-agent-shell-tree-language-and-ambiguity-boundary ()
  "Programming languages, ordinary prose and ambiguous panels stay literal."
  (dolist (markdown '("```python\nRoot\n├─ One\n└─ Two\n```\n"
                      "Root\n├─ One\n└─ Two\n"
                      "```text\nRoot\n└─ One\n```\n"
                      "```text\nRoot\n├─ One\n│  └─ \n```\n"))
    (with-temp-buffer
      (setq major-mode 'agent-shell-mode)
      (let* ((rendered (agent-shell-markdown-convert markdown))
             (spoken (emacsvox-agent-shell--prepare-speech-text rendered)))
        (should (string-match-p "[├└]─" spoken))
        (should-not (text-property-not-all
                     0 (length rendered) 'emacsvox-text-tree-prefix nil rendered))))))

(ert-deftest emacsvox-agent-shell-tree-streaming-waits-for-closed-block ()
  "An open fence remains literal until the completed tree is rendered."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (insert "```text\nRoot\n|-- First\n`-- Second\n")
    (agent-shell-markdown-replace-markup)
    (should (string-match-p "|-- First" (emacsvox-agent-shell--prepare-speech-text (buffer-string))))
    (goto-char (point-max))
    (insert "```\n")
    (agent-shell-markdown-replace-markup)
    (let ((spoken (emacsvox-agent-shell--prepare-speech-text (buffer-string))))
      (should (string-match-p "Tree. Root\nLevel 1. First\nSecond" spoken))
      (should-not (string-match-p "|--" spoken)))))

(ert-deftest emacsvox-agent-shell-response-navigation-omits-source-copy-control ()
  "Read the language and literal code without the rendered copy button."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (setq-local agent-shell-section-functions nil)
    (insert "Transcript\n")
    (emacsvox-agent-shell-test--render-response-section
     :namespace-id "copy-test" :block-id "1-agent_message_chunk"
     :body "Before\n\n```bash\necho '⧉'\n```\n\nAfter")
    (let ((source (buffer-string)))
      (should (string-match-p "bash ⧉" source))
      (dolist (limit '(4096 nil))
        (goto-char (point-max))
        (let* ((emacsvox-agent-shell-block-navigation-max-characters limit)
               (events (emacsvox-agent-shell-test--capture-events
                         (cl-letf (((symbol-function 'set-transient-map) #'ignore))
                           (emacsvox-agent-shell-previous-response))))
               (speech (cadr (assq 'speak events))))
          (should (equal (split-string speech)
                         '("Before" "bash" "echo" "'⧉'" "After")))))
      (should (equal-including-properties source (buffer-string))))))

(ert-deftest emacsvox-agent-shell-response-navigation-omits-table-borders ()
  "Real response navigation and continuous speech omit rendered table chrome."
  (dolist (unicode '(nil t))
    (with-temp-buffer
      (setq major-mode 'agent-shell-mode)
      (setq-local agent-shell-section-functions nil)
      (let ((agent-shell-markdown-table-use-unicode-borders unicode))
        (insert "Transcript\n")
        (emacsvox-agent-shell-test--render-response-section
         :namespace-id "table-test" :block-id "1-agent_message_chunk"
         :body "Before\n\n| Available data | Adds |\n|---|---|\n| Applications | Dates |\n\nAfter"))
      (let ((source (buffer-string))
            (emacsvox-agent-shell--block-navigation-type 'agent-response))
        (should (string-match-p (if unicode "│" "|") source))
        (goto-char (point-min))
        (let* ((events (emacsvox-agent-shell-test--capture-events
                        (cl-letf (((symbol-function 'set-transient-map) #'ignore))
                          (emacsvox-agent-shell-repeat-next-block))))
               (speech (cadr (seq-find (lambda (event) (eq (car event) 'speak)) events)))
               (continuous (emacsvox-agent-shell--prepare-speech-text source)))
          (dolist (text (list speech continuous))
            (should (stringp text))
            (should-not (string-match-p "[│─├┼┤|]" text))
            (dolist (cell '("Before" "Available data" "Adds" "Applications" "Dates" "After"))
              (should (string-match-p cell text)))))
        (should (equal-including-properties source (buffer-string)))
        (goto-char (point-min))
        (search-forward (if unicode "│" "|"))
        (should (eq (char-before) (if unicode ?│ ?|)))))))

(ert-deftest emacsvox-agent-shell-visual-chrome-filter-is-property-scoped ()
  "Ordinary matching Unicode characters should remain available to speech."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (let ((text "▶ ✶ Thinking"))
      (should (eq (emacsvox-agent-shell--prepare-speech-text text) text)))))

(ert-deftest emacsvox-agent-shell-transforms-before-native-preparation ()
  "Native Agent Shell text is transformed once before plans are frozen."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (setq-local
     emacsvox-aural-source-transform-function
     #'emacsvox-agent-shell--prepare-speech-text)
    (let* ((emacsvox-agent-shell--chat-label-context
            '(:category agent-shell-chat-me :text "Me"))
           (context
            '(:module agent-shell
              :mode agent-shell-mode
              :mode-lineage (agent-shell-mode comint-mode)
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
          "hello" :facts '(:role agent-response) :context context)))
      (should
       (equal
        (substring-no-properties
         (emacsvox-aural-submission-content submission))
        "Me. hello"))
      (should (emacsvox-aural-prepared-text-p spoken))
      (should (equal (substring-no-properties spoken) "Me. hello"))
      (let (adapted)
        (emacsvox-agent-shell--tts-speak-around
         (lambda (text) (setq adapted text)) spoken)
        (should (eq adapted spoken))
        (should (emacsvox-aural-prepared-text-p adapted))
        (should
         (equal (substring-no-properties adapted) "Me. hello"))))))

(ert-deftest emacsvox-agent-shell-markdown-face-inventory-is-current ()
  "Every current agent-shell Markdown face should be classified."
  (let ((configured
         (sort
          (append
           (mapcar #'car emacsvox-agent-shell--markdown-face-voice-map)
           emacsvox-agent-shell--markdown-unvoiced-faces
           nil)
          (lambda (a b) (string< (symbol-name a) (symbol-name b)))))
        (current
         (sort
          (seq-filter
           (lambda (face)
             (string-prefix-p "agent-shell-markdown-" (symbol-name face)))
           (face-list))
          (lambda (a b) (string< (symbol-name a) (symbol-name b))))))
    (should (equal configured current))
    (dolist (face configured)
      (should (facep face)))))

(ert-deftest emacsvox-agent-shell-markdown-face-voices-are-explicit ()
  "Markdown faces should resolve to declared or intentionally plain voices."
  (dolist (entry emacsvox-agent-shell--markdown-face-voice-map)
    (should
     (eq (voice-setup-get-voice-for-face (car entry)) (cadr entry))))
  (dolist (face emacsvox-agent-shell--markdown-unvoiced-faces)
    (should-not (voice-setup-get-voice-for-face face))))

(ert-deftest emacsvox-agent-shell-rendered-markdown-has-semantic-voices ()
  "Actual agent-shell Markdown output should retain the configured voices."
  (with-temp-buffer
    (insert
     (concat
      "# Heading one\n## Heading two\n### Heading three\n"
      "#### Heading four\n##### Heading five\n###### Heading six\n\n"
      "**bold** *italic* ~~obsolete~~ `inline` "
      "[link](https://example.test)\n\n> quotation\n\n"
      "```elisp\n(message hello)\n```\n\n"
      "| Name | Value |\n| --- | --- |\n| One | 1 |\n| Two | 2 |\n"))
    (agent-shell-markdown-replace-markup)
    (let ((case-fold-search nil))
      (dolist
          (entry
           '(("Heading one" . voice-brighten)
             ("Heading two" . voice-animate)
             ("Heading three" . voice-lighten)
             ("Heading four" . voice-smoothen)
             ("Heading five" . voice-monotone)
             ("Heading six" . voice-monotone-extra)
             ("bold" . voice-bolden)
             ("italic" . voice-animate)
             ("obsolete" . voice-annotate)
             ("inline" . voice-monotone-extra)
             ("link" . voice-bolden)
             ("quotation" . voice-lighten)
             ("elisp" . voice-smoothen)
             ("message" . voice-monotone-extra)
             ("Name" . voice-bolden)
             ("│" . inaudible)
             ("Two" . nil)))
        (goto-char (point-min))
        (should (search-forward (car entry) nil t))
        (goto-char (match-beginning 0))
        (should (eq (tts-get-style) (cdr entry)))
        (should (equal (get-text-property (point) 'face)
                       (get-text-property (point) 'font-lock-face)))))))

(ert-deftest emacsvox-agent-shell-speech-copy-preserves-current-and-legacy-faces ()
  "Speech copies should retain rendered faces across Agent Shell copy schemes."
  (with-temp-buffer
    (insert "# Heading\n\n| Name | Value |\n| --- | --- |\n| One | 1 |\n")
    (agent-shell-markdown-replace-markup)
    (let ((rendered (buffer-string)))
      (should (eq (emacsvox-agent-shell--prepare-speech-text rendered)
                  rendered))
      ;; Current Agent Shell centralizes plain copying in the buffer's
      ;; substring filter; rendered Markdown no longer carries a yank handler.
      (should-not
       (text-property-not-all
        0 (length rendered) 'yank-handler nil rendered))
      (setq major-mode 'agent-shell-mode)
      (let ((spoken
             (emacsvox-agent-shell--prepare-speech-text rendered)))
        (should-not
         (text-property-not-all
          0 (length spoken) 'yank-handler nil spoken))
        (should
         (eq (emacsvox-agent-shell-test--face-at-text spoken "Heading")
             'agent-shell-markdown-header-1))
        (should-not (string-match-p "│" spoken))
        (should
         (eq (emacsvox-agent-shell-test--face-at-text spoken "Name")
             'agent-shell-markdown-table-header))
        ;; Exercise the same copy primitive used by `tts-speak'.
        (with-temp-buffer
          (let ((yank-excluded-properties tts-yank-excluded-properties))
            (insert-for-yank spoken))
          (goto-char (point-min))
          (should (eq (tts-get-style) 'voice-brighten))))
      ;; Older Agent Shell renderers attached a handler that made paste plain.
      ;; Retain the compatibility path without mutating the source string.
      (let ((legacy (copy-sequence rendered)))
        (put-text-property
         0 (length legacy) 'yank-handler
         (list (lambda (text) (insert (substring-no-properties text))))
         legacy)
        (let ((spoken
               (emacsvox-agent-shell--prepare-speech-text legacy)))
          (should
           (text-property-not-all
            0 (length legacy) 'yank-handler nil legacy))
          (should-not
           (text-property-not-all
            0 (length spoken) 'yank-handler nil spoken))
          (should
           (eq (emacsvox-agent-shell-test--face-at-text spoken "Heading")
               'agent-shell-markdown-header-1)))))))

(ert-deftest emacsvox-agent-shell-disable-cleans-existing-buffer-state ()
  "Disabling support should cancel pending work in existing shell buffers."
  (let ((buffer (generate-new-buffer " *agent-shell-cleanup-test*"))
        (saved-hook agent-shell-mode-hook)
        (saved-advice (emacsvox-agent-shell-test--saved-advice-state))
        state timer fired)
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (setq major-mode 'agent-shell-mode)
            (setq state
                  (list (cons :buffer buffer)
                        (cons :event-subscriptions nil)))
            (setq-local agent-shell--state state)
            (setq-local emacsvox-agent-shell--pending-bodies
                        (make-hash-table :test #'equal))
            (puthash "request-agent_message_chunk" "pending"
                     emacsvox-agent-shell--pending-bodies)
            (setq-local emacsvox-agent-shell--pending-speech-qualified-ids
                        '("request-agent_message_chunk"))
            (setq-local emacsvox-agent-shell--permission-action-cache
                        (make-hash-table :test #'equal))
            (puthash "permission" '((:option . "Allow"))
                     emacsvox-agent-shell--permission-action-cache)
            (setq-local emacsvox-agent-shell--tool-call-status-cache
                        (make-hash-table :test #'equal))
            (puthash "tool" "in_progress"
                     emacsvox-agent-shell--tool-call-status-cache)
            (setq-local emacsvox-agent-shell--setting-warning-cache
                        (make-hash-table :test #'equal))
            (puthash "bootstrapping-set-model-unapplied" "digest"
                     emacsvox-agent-shell--setting-warning-cache)
            (setq timer (run-with-timer 0.1 nil
                                        (lambda () (setq fired t))))
            (setq-local emacsvox-agent-shell--pending-speech-timer timer))
          (emacsvox-agent-shell-enable)
          (with-current-buffer buffer
            (should (= 4 (length (map-elt
                                  agent-shell--state
                                  :event-subscriptions))))
            (should
             (eq emacsvox-aural-source-transform-function
                 #'emacsvox-agent-shell--prepare-speech-text))
            (should (memq #'emacsvox-agent-shell--buffer-cleanup
                          kill-buffer-hook))
            (should (memq #'emacsvox-agent-shell--buffer-cleanup
                          change-major-mode-hook))
            (should
             (memq #'emacsvox-agent-shell--record-response-section
                   agent-shell-section-functions))
            (should
             (memq #'emacsvox-agent-shell--table-navigation-post-command
                   post-command-hook)))
          (emacsvox-agent-shell-disable)
          (emacsvox-agent-shell-disable)
          (sit-for 0.15)
          (should-not fired)
          (with-current-buffer buffer
            (should-not
             (local-variable-p
              'emacsvox-aural-source-transform-function))
            (should-not emacsvox-agent-shell--pending-speech-timer)
            (should-not emacsvox-agent-shell--pending-speech-qualified-ids)
            (should-not emacsvox-agent-shell--pending-bodies)
            (should-not emacsvox-agent-shell--response-turn-active-p)
            (should-not emacsvox-agent-shell--permission-subscription)
            (should-not
             emacsvox-agent-shell--permission-response-subscription)
            (should-not emacsvox-agent-shell--permission-action-cache)
            (should-not emacsvox-agent-shell--lifecycle-subscription)
            (should-not emacsvox-agent-shell--tool-call-subscription)
            (should-not emacsvox-agent-shell--tool-call-status-cache)
            (should-not emacsvox-agent-shell--setting-warning-cache)
            (should-not (map-elt agent-shell--state
                                 :event-subscriptions))
            (should-not (memq #'emacsvox-agent-shell--buffer-cleanup
                              kill-buffer-hook))
            (should-not (memq #'emacsvox-agent-shell--buffer-cleanup
                              change-major-mode-hook))
            (should-not
             (memq #'emacsvox-agent-shell--record-response-section
                   agent-shell-section-functions))
            (should-not
             (memq #'emacsvox-agent-shell--table-navigation-post-command
                   post-command-hook))))
      (when (timerp timer)
        (cancel-timer timer))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (setq agent-shell-mode-hook saved-hook)
      (emacsvox-agent-shell-test--restore-advice-state saved-advice))))

(ert-deftest emacsvox-agent-shell-mode-change-cleans-buffer-state ()
  "Changing major mode should cancel timers and remove subscriptions."
  (let ((buffer (generate-new-buffer " *agent-shell-mode-cleanup-test*"))
        state timer fired)
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (setq major-mode 'agent-shell-mode)
            (setq state
                  (list (cons :buffer buffer)
                        (cons :event-subscriptions nil)))
            (setq-local agent-shell--state state)
            (emacsvox-agent-shell--buffer-setup)
            (setq timer (run-with-timer 0.1 nil
                                        (lambda () (setq fired t))))
            (setq-local emacsvox-agent-shell--pending-speech-timer timer
                        emacsvox-agent-shell--pending-speech-qualified-ids
                        '("pending"))
            (setq-local emacsvox-agent-shell--pending-bodies
                        (make-hash-table :test #'equal))
            (puthash "pending" "text"
                     emacsvox-agent-shell--pending-bodies)
            (should
             (eq emacsvox-aural-source-transform-function
                 #'emacsvox-agent-shell--prepare-speech-text))
            (should
             (memq #'emacsvox-agent-shell--record-response-section
                   agent-shell-section-functions))
            (fundamental-mode))
          (sit-for 0.15)
          (should-not fired)
          (should-not (map-elt state :event-subscriptions))
          (with-current-buffer buffer
            (should-not
             (local-variable-p
              'emacsvox-aural-source-transform-function))
            (should-not emacsvox-agent-shell--pending-speech-timer)
            (should-not emacsvox-agent-shell--pending-speech-qualified-ids)
            (should-not emacsvox-agent-shell--pending-bodies)
            (should-not emacsvox-agent-shell--response-turn-active-p)
            (should-not
             (memq #'emacsvox-agent-shell--record-response-section
                   agent-shell-section-functions))))
      (when (timerp timer)
        (cancel-timer timer))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest emacsvox-agent-shell-buffer-death-cleans-buffer-state ()
  "Killing a shell buffer should cancel speech and unsubscribe its events."
  (let ((buffer (generate-new-buffer " *agent-shell-kill-cleanup-test*"))
        state timer fired)
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (setq major-mode 'agent-shell-mode)
            (setq state
                  (list (cons :buffer buffer)
                        (cons :event-subscriptions nil)))
            (setq-local agent-shell--state state)
            (emacsvox-agent-shell--buffer-setup)
            (setq timer (run-with-timer 0.1 nil
                                        (lambda () (setq fired t))))
            (setq-local emacsvox-agent-shell--pending-speech-timer timer))
          (kill-buffer buffer)
          (sit-for 0.15)
          (should-not fired)
          (should-not (map-elt state :event-subscriptions)))
      (when (timerp timer)
        (cancel-timer timer))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest emacsvox-agent-shell-end-to-end-vocabulary-is-registered ()
  "Every Agent Shell presentation category has registered intent."
  (dolist
      (id
       '(agent-user-prompt agent-plan agent-block agent-source-block
         agent-table agent-table-cell agent-viewport agent-prompt-editor
         agent-error agent-block-kind agent-tool-status agent-table-row
         agent-table-column agent-source-language agent-speech-level
         agent-viewport-mode agent-prompt-disposition agent-input-state
         agent-input-state-changed
         agent-permission-result agent-session-opened
         agent-session-interrupted agent-setting-changed
         agent-content-inspected agent-content-copied agent-table-entered
         agent-table-exited agent-viewport-opened agent-viewport-refreshed
         agent-prompt-opened agent-prompt-submitted agent-prompt-cancelled
         agent-tool-status-changed agent-permission-requested
         agent-permission-resolved agent-diff agent-turn-origin
         agent-setting-id agent-setting-value agent-steering-result
         agent-queue-state agent-queue-count agent-list-kind agent-list-indent
         agent-list-marker agent-diff-files agent-diff-hunks
         agent-tool-output-updated agent-permission-details-updated
         agent-steering-resolved agent-queue-changed agent-list-item-created
         agent-list-indentation-changed agent-list-ended agent-diff-opened))
    (should (emacsvox-aural-semantic id))))

(ert-deftest emacsvox-agent-shell-content-categories-carry-specific-intent ()
  "Turn content must expose its role before compatibility output."
  (dolist
      (entry
       '((agent-message . agent-response)
         (user-message . agent-user-prompt)
         (thought . agent-thought)
         (tool-call . agent-tool)
         (permission . permission-request)
         (plan . agent-plan)
         (error . agent-error)
         (unknown . agent-block)))
    (should
     (eq
      (plist-get
       (emacsvox-agent-shell-content-facts (car entry))
       :role)
      (cdr entry))))
  (let* ((presentations
          (emacsvox-agent-shell-test--capture-presentations
            (let ((emacsvox-agent-shell-speech-level 'full))
              (emacsvox-agent-shell--speak-content "One step" 'plan))))
         (presentation (car presentations)))
    (should (eq (car presentation) 'submit))
    (should (eq (plist-get (nth 2 presentation) :role) 'agent-plan))
    (should (eq (nth 3 presentation) 'agent-shell))
    (should (eq (nth 4 presentation) 'continuous))
    (should (eq (plist-get (nth 5 presentation) :module) 'agent-shell))))

(ert-deftest emacsvox-agent-shell-source-block-presentation-is-complete ()
  "Source-block inspection carries role, language, module, and occasion."
  (emacsvox-agent-shell-test--with-rendered-source-blocks
    (setq major-mode 'agent-shell-mode)
    (goto-char (point-min))
    (search-forward "(message")
    (backward-char (length "(message"))
    (let* ((presentations
            (emacsvox-agent-shell-test--capture-presentations
              (emacsvox-agent-shell-speak-source-block)))
           (presentation (car presentations))
           (facts (nth 2 presentation)))
      (should (eq (plist-get facts :role) 'agent-source-block))
      (should
       (equal (plist-get facts :events) '(agent-content-inspected)))
      (should (equal (plist-get facts :agent-source-language) "elisp"))
      (should (eq (nth 3 presentation) 'agent-shell))
      (should (eq (nth 4 presentation) 'inspection)))))

(ert-deftest emacsvox-agent-shell-table-presentation-is-complete ()
  "Table-cell navigation carries logical coordinates and source context."
  (emacsvox-agent-shell-test--with-rendered-table
      "| Name | Role |\n|---|---|\n| Alice | Engineer |\n"
    (goto-char (point-min))
    (search-forward "Engineer")
    (backward-char (length "Engineer"))
    (let* ((presentations
            (emacsvox-agent-shell-test--capture-presentations
              (emacsvox-agent-shell--table-cell-feedback)))
           (presentation (car presentations))
           (facts (nth 2 presentation)))
      (should (= (length presentations) 1))
      (should (eq (car presentation) 'submit))
      (should (eq (plist-get facts :role) 'agent-table-cell))
      (should (equal (plist-get facts :events) '(focus-entered)))
      (should (= (plist-get facts :agent-table-row) 1))
      (should (= (plist-get facts :agent-table-column) 1))
      (should (eq (nth 4 presentation) 'navigation)))))

(ert-deftest emacsvox-agent-shell-table-commands-use-native-submissions ()
  "Explicit table inspection, copy, and settings should submit natively."
  (emacsvox-agent-shell-test--with-rendered-table
      "| Name | Role |\n|---|---|\n| Alice | Engineer |\n"
    (goto-char (point-min))
    (search-forward "Engineer")
    (backward-char (length "Engineer"))
    (let ((emacsvox-agent-shell-table-data-position 'first)
          (emacsvox-agent-shell-table-titles '(column row))
          (kill-ring nil)
          (kill-ring-yank-pointer nil))
      (let ((presentations
             (emacsvox-agent-shell-test--capture-presentations
               (emacsvox-agent-shell-table-speak-context)
               (emacsvox-agent-shell-table-speak-dimensions)
               (emacsvox-agent-shell-table-speak-row)
               (emacsvox-agent-shell-table-speak-column)
               (emacsvox-agent-shell-table-copy-cell)
               (cl-letf (((symbol-function 'read-char-choice)
                          (lambda (&rest _) ?c)))
                 (emacsvox-agent-shell-table-select-speaking-method)))))
        (should (= (length presentations) 6))
        (should
         (equal (mapcar #'car presentations)
                '(submit submit submit submit submit submit)))
        (dolist (presentation presentations)
          (should (eq (nth 3 presentation) 'agent-shell))
          (should (memq (nth 4 presentation)
                        '(inspection state-change))))))))

(ert-deftest emacsvox-agent-shell-tool-presentation-is-complete ()
  "Tool transitions expose status intent before their compatibility cue."
  (let ((emacsvox-agent-shell-speak-tool-calls t)
        (emacsvox-agent-shell-tool-output-verbosity 'status)
        (emacsvox-agent-shell-foreground-speech-level 'full))
    (with-temp-buffer
      (let* ((presentations
              (emacsvox-agent-shell-test--capture-presentations
                (emacsvox-agent-shell--handle-tool-call-update
                 (emacsvox-agent-shell-test--tool-call-event
                  "reader" "in_progress" "Read README"))))
             (presentation (car presentations))
             (facts (nth 2 presentation)))
        (should (eq (plist-get facts :role) 'agent-tool))
        (should
         (equal
          (plist-get facts :events) '(agent-tool-status-changed)))
        (should (eq (plist-get facts :agent-tool-status) 'in-progress))
        (should (eq (nth 4 presentation) 'notification))))))

(ert-deftest emacsvox-agent-shell-viewport-submit-presentation-is-complete ()
  "Viewport submission exposes prompt disposition in one native transaction."
  (let ((agent-shell-prefer-viewport-interaction t)
        (agent-shell-session-strategy 'new-deferred))
    (with-temp-buffer
      (setq major-mode 'agent-shell-viewport-edit-mode)
      (cl-letf
          (((symbol-function
             'agent-shell-viewport-compose-send-and-wait-for-response)
            #'ignore)
           ((symbol-function
             'emacsvox-agent-shell--viewport-submit-disposition)
            (lambda () 'submitted)))
        (let* ((presentations
                (emacsvox-agent-shell-test--capture-presentations
                  (call-interactively
                   #'agent-shell-viewport-compose-send)))
               (presentation (car presentations))
               (facts (nth 2 presentation)))
          (should (= 1 (length presentations)))
          (should (eq (car presentation) 'submit))
          (should (eq (plist-get facts :role) 'agent-prompt-editor))
          (should
           (equal
            (plist-get facts :events) '(agent-prompt-submitted)))
          (should
           (eq (plist-get facts :agent-prompt-disposition) 'submitted))
          (should (eq (nth 4 presentation) 'state-change)))))))

(ert-deftest emacsvox-agent-shell-viewport-controls-are-native ()
  "Viewport display, editing, refresh, and mode feedback submit atomically."
  (cl-letf (((symbol-function 'ems-interactive-p)
             (lambda (&rest _) t))
            ((symbol-function 'emacsvox-agent-shell--brief-session-speech)
             (lambda (&optional _) "Codex agent, viewport 2 of 3, view.")))
    (dolist
        (case
         '((emacsvox-agent-shell--viewport-show-buffer-after
            "Codex agent, viewport 2 of 3, view." navigation)
           (emacsvox-agent-shell--prompt-compose-after
            "Compose prompt" edit)
           (emacsvox-agent-shell--viewport-refresh-after
            "Viewport refreshed" state-change)
           (emacsvox-agent-shell--viewport-view-mode-after
            "Codex agent, viewport 2 of 3, view." state-change)
           (emacsvox-agent-shell--viewport-edit-mode-after
            "Codex agent, viewport 2 of 3, view." state-change)))
      (let* ((presentations
              (emacsvox-agent-shell-test--capture-presentations
                (funcall (car case))))
             (presentation (car presentations)))
        (should (= 1 (length presentations)))
        (should (eq (car presentation) 'submit))
        (should (equal (nth 1 presentation) (cadr case)))
        (should (eq (nth 3 presentation) 'agent-shell))
        (should (eq (nth 4 presentation) (nth 2 case)))))))

(defmacro emacsvox-agent-shell-test--with-session-buffer (&rest body)
  "Run BODY in a disposable shell buffer with normal cleanup hooks.
`with-temp-buffer' inhibits the kill hook that removes frame subscriptions."
  (declare (indent 0) (debug t))
  (let ((buffer (make-symbol "session")))
    `(let ((,buffer (generate-new-buffer " *Agent Shell test*")))
       (unwind-protect
           (with-current-buffer ,buffer ,@body)
         (when (buffer-live-p ,buffer) (kill-buffer ,buffer))))))

(defmacro emacsvox-agent-shell-test--with-current-session (&rest body)
  "Run BODY with current upstream rendering and event dispatch, without IO."
  (declare (indent 0) (debug t))
  `(emacsvox-agent-shell-test--with-session-buffer
     (setq major-mode 'agent-shell-mode)
     (setq-local agent-shell--state
                 (agent-shell--make-state
                  :buffer (current-buffer)
                  :agent-config '((:shell-prompt . "Test> "))))
     (setf (alist-get :initialized agent-shell--state) t
           (alist-get :init-finished agent-shell--state) t
           (alist-get :id (alist-get :session agent-shell--state)) "test-session")
     (setq-local comint-last-output-start (copy-marker (point)))
     (setq-local comint-input-ring (make-ring comint-input-ring-size))
     (setq-local shell-maker--config
                 (agent-shell--make-shell-maker-config :prompt "Test> "))
     (setq-local comint-prompt-regexp "^Test> ")
     (let ((start (point)))
       (insert (propertize "Test> " 'field 'prompt))
       (setq-local comint-last-prompt
                   (cons (copy-marker start) (copy-marker (point)))))
     (setq-local emacsvox-comint-autospeak t)
     (setq-local emacsvox-agent-shell-speech-level 'full)
     (setq-local agent-shell-section-functions
                 '(emacsvox-agent-shell--record-response-section))
     (emacsvox-agent-shell--lifecycle-event-setup)
     (emacsvox-agent-shell--tool-call-event-setup)
     (emacsvox-agent-shell--permission-event-setup)
     (let ((process (make-pipe-process :name "agent-shell-test" :buffer (current-buffer) :noquery t :sentinel #'ignore)))
       (cl-letf (((symbol-function 'emacsvox-agent-shell--session-focused-p) (lambda (&optional _) t))
                 ((symbol-function 'shell-maker--process) (lambda () process))
                 ((symbol-function 'agent-shell--append-transcript) #'ignore)
               ((symbol-function 'agent-shell-heartbeat-start) #'ignore)
               ((symbol-function 'agent-shell-heartbeat-stop) #'ignore))
       (unwind-protect (progn ,@body)
         (delete-process process)
         (emacsvox-agent-shell--buffer-cleanup))))))

(defun emacsvox-agent-shell-test--check-response-marks (command)
  "Check live and retained output from COMMAND on a marked response."
  (let* ((out (emacsvox-test--command-output command))
         (wire (car out)))
    (emacsvox-test--check-live-only out "Pears")
    (should (string-search "Apple" wire))
    (should (string-search "hidden password" wire))
    (should (string-search "Lime" wire))
    (should-not (string-match-p "Muted\\|Mask\\|Fern" wire))
    (let ((print-length nil) (print-level nil) (print-circle t))
      (should-not (string-search "Mask" (prin1-to-string (cdr out)))))
    wire))

(ert-deftest emacsvox-agent-shell-diagram-return-respects-current-labels ()
  "Reading a panel must not disclose a label in a later branch cue."
  (require 'emacsvox-test-speech)
  (dolist (mode '(agent-shell-mode agent-shell-viewport-view-mode))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (insert (agent-shell-markdown-convert
                 (concat "```text\n"
                         (string-replace "win-hybrid-ss.exe" "Apple Pears Muted Mask Fern Lime"
                                         emacsvox-agent-shell-test--diagram)
                         "\n```\n")))
        (emacsvox-agent-shell-test--diagram-setup mode)
        (emacsvox-agent-shell-test--mark-words)
        (goto-char (point-min))
        (search-forward "Open JTalk")
        (let* ((voice-lock-mode t)
               (wire (emacsvox-agent-shell-test--check-response-marks
                      #'emacsvox-agent-shell-speak-source-block)))
          (should (string-search "Returning to the branch point" wire))
          (should (= 1 (1- (length (split-string wire "End of diagram")))))
          (should (= 1 (1- (length (split-string wire "Pears"))))))))))

(ert-deftest emacsvox-agent-shell-diagram-masked-label-keeps-one-block ()
  "A concealed stage is part of one diagram and one source block."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (emacsvox-agent-shell-test--with-current-session
      (switch-to-buffer (current-buffer))
      (emacsvox-agent-shell--buffer-setup)
      (setq-local emacsvox-agent-shell-speech-level 'response)
      (let ((emacsvox-agent-shell-signal-processing nil))
        (agent-shell--emit-event :event 'input-submitted)
        (emacsvox-agent-shell-test--render-response-section
         :namespace-id "current" :block-id "1-agent_message_chunk"
         :body (concat "```text\n"
                       (string-replace "win-hybrid-ss.exe" "Mask"
                                       emacsvox-agent-shell-test--diagram)
                       "\n```\n"))
        (emacsvox-agent-shell-test--mark-words)
        (dolist (command (list (lambda () (interactive)
                                 (agent-shell--emit-event
                                  :event 'turn-complete :data '((:stop-reason . "end_turn"))))
                               #'emacsvox-agent-shell-speak-last-response
                               #'emacsvox-agent-shell-speak-response-overview))
          (let* ((out (emacsvox-test--command-output command))
                 (wire (car out))
                 (print-length nil) (print-level nil) (print-circle t))
            (should-not (string-search "Mask" (prin1-to-string out)))
            (should (string-search "hidden password" wire))
            (if (eq command #'emacsvox-agent-shell-speak-response-overview)
                (progn
                  (should (string-search "1 code block," wire))
                  (should (string-search "1 diagram." wire)))
              (should (= 1 (1- (length (split-string wire "End of diagram")))))
              (should (string-search "Returning to the branch point" wire)))))))))

(ert-deftest emacsvox-agent-shell-response-overview-protects-streamed-words ()
  "Apply speech marks to automatic speech and the overview before shortening."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (emacsvox-agent-shell-test--with-current-session
      (switch-to-buffer (current-buffer))
      (setq-local emacsvox-agent-shell-speech-level 'response)
      (let ((emacsvox-agent-shell-signal-processing nil)
            (voice-lock-mode t))
        (agent-shell--emit-event :event 'input-submitted)
        (emacsvox-agent-shell-test--render-response-section
         :namespace-id "current" :block-id "1-agent_message_chunk"
         :body "**Apple** Pears Muted Mask ")
        (emacsvox-agent-shell-test--render-response-section
         :namespace-id "current" :block-id "1-agent_message_chunk"
         :body "Fern Lime. Second sentence." :append t)
        (emacsvox-agent-shell-test--mark-words)
        (dolist (command
                 (list (lambda () (interactive)
                         (agent-shell--emit-event
                          :event 'turn-complete :data '((:stop-reason . "end_turn"))))
                       #'emacsvox-agent-shell-speak-last-response
                       #'emacsvox-agent-shell-speak-response-overview))
          (let ((wire (emacsvox-agent-shell-test--check-response-marks command)))
            (if (eq command #'emacsvox-agent-shell-speak-response-overview)
                (should-not (string-search "Second" wire))
              (should (string-search "Second" wire)))))))))

(ert-deftest emacsvox-agent-shell-response-stops-at-the-rendered-body ()
  "Keep genuine chunks but leave neighbouring input out of the answer."
  (emacsvox-agent-shell-test--with-current-session
    (let ((emacsvox-agent-shell-signal-processing nil)
          (inhibit-read-only t))
      (agent-shell--emit-event :event 'input-submitted)
      (emacsvox-agent-shell-test--render-response-section
       :namespace-id "current" :block-id "1-agent_message_chunk" :body "Apple ")
      (emacsvox-agent-shell-test--render-response-section
       :namespace-id "current" :block-id "1-agent_message_chunk" :body "**Lime**" :append t)
      (goto-char (point-min))
      (search-forward "Lime")
      (insert (propertize "Draft" 'field 'input))
      (should (equal (emacsvox-agent-shell-test--capture-events
                       (agent-shell--emit-event
                        :event 'turn-complete :data '((:stop-reason . "end_turn"))))
                     '((speak "Apple Lime"))))
      (should (equal emacsvox-agent-shell--last-completed-answer "Apple Lime"))
      (should (string-suffix-p "Draft" (string-trim (buffer-string)))))))

(ert-deftest emacsvox-agent-shell-session-change-discards-pending-answer ()
  "A late completion must not publish the previous session's partial answer."
  (dolist (event '(session-selected session-restored))
    (emacsvox-agent-shell-test--with-current-session
      (let ((emacsvox-agent-shell-signal-processing nil))
        (agent-shell--emit-event :event 'input-submitted)
        (emacsvox-agent-shell-test--render-response-section
         :namespace-id "old" :block-id "1-agent_message_chunk" :body "Old private reply")
        (let ((pair (gethash "old-1-agent_message_chunk"
                             emacsvox-agent-shell--pending-section-markers)))
          (cl-letf (((symbol-function 'shell-maker-history) (lambda () nil)))
            (agent-shell--emit-event :event event))
          (should-not (marker-buffer (car pair)))
          (should-not (marker-buffer (cdr pair)))
          (should-not emacsvox-agent-shell--pending-speech-qualified-ids)
          (should-not (emacsvox-agent-shell-test--capture-events
                        (agent-shell--emit-event
                         :event 'turn-complete :data '((:stop-reason . "end_turn")))))
          (should-not emacsvox-agent-shell--last-completed-answer))))))

(ert-deftest emacsvox-agent-shell-response-finished-while-narrowed ()
  "Save the complete answer for review without speaking outside the restriction."
  (require 'emacsvox-test-speech)
  (dolist (tail '(nil t))
    (save-window-excursion
      (emacsvox-agent-shell-test--with-current-session
        (switch-to-buffer (current-buffer))
        (let ((emacsvox-agent-shell-signal-processing nil)
              (voice-lock-mode t))
          (agent-shell--emit-event :event 'input-submitted)
          (emacsvox-agent-shell-test--render-response-section
           :namespace-id "current" :block-id "1-agent_message_chunk"
           :body "Apple Pears Muted Mask Fern Lime.")
          (emacsvox-agent-shell-test--mark-words)
          (let* ((start (if tail (1- (point-max)) (point-min)))
                 (end (1+ start)))
            (narrow-to-region start end)
            (goto-char start)
            (should-not (emacsvox-agent-shell-test--capture-events
                          (agent-shell--emit-event
                           :event 'turn-complete :data '((:stop-reason . "end_turn")))))
            (should-not emacsvox-agent-shell--pending-section-markers)
            (should-not emacsvox-agent-shell--pending-speech-qualified-ids)
            (emacsvox-agent-shell-test--check-response-marks
             #'emacsvox-agent-shell-speak-last-response)
            (should (= (point) (point-min) start))
            (should (= (point-max) end))))))))

(ert-deftest emacsvox-agent-shell-out-of-turn-narrowing-releases-markers ()
  "Discard an inaccessible delayed message without stranding its markers."
  (emacsvox-agent-shell-test--with-current-session
    (let ((emacsvox-agent-shell-speech-delay 60))
      (emacsvox-agent-shell-test--render-response-section
       :namespace-id "out-of-turn" :block-id "one-agent_message_chunk" :body "Late message")
      (let ((pair (gethash "out-of-turn-one-agent_message_chunk"
                           emacsvox-agent-shell--out-of-turn-section-markers)))
        (cancel-timer emacsvox-agent-shell--out-of-turn-speech-timer)
        (narrow-to-region (point-min) (1+ (point-min)))
        (should-not (emacsvox-agent-shell-test--capture-events
                      (emacsvox-agent-shell--deliver-out-of-turn-pending (current-buffer))))
        (should-not (marker-buffer (car pair)))
        (should-not (marker-buffer (cdr pair)))))))

(ert-deftest emacsvox-agent-shell-response-checks-marks-changed-after-completion ()
  "Keep both completed fragments distinct from the next turn and the draft."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (emacsvox-agent-shell-test--with-current-session
      (switch-to-buffer (current-buffer))
      (let ((emacsvox-agent-shell-signal-processing nil)
            (voice-lock-mode t)
            (inhibit-read-only t))
        (agent-shell--emit-event :event 'input-submitted)
        (emacsvox-agent-shell-test--render-response-section
         :namespace-id "one" :block-id "1-agent_message_chunk"
         :body "  **Apple** Pears Muted Mask Fern Lime. ")
        (emacsvox-agent-shell-test--render-response-section
         :namespace-id "one" :block-id "2-agent_message_chunk" :body "Pears again.")
        (emacsvox-agent-shell-test--capture-events
          (agent-shell--emit-event :event 'turn-complete :data '((:stop-reason . "end_turn"))))
        (agent-shell--emit-event :event 'input-submitted)
        (emacsvox-agent-shell-test--render-response-section
         :namespace-id "two" :block-id "1-agent_message_chunk" :body "Unfinished")
        (emacsvox-agent-shell-test--mark-words)
        (let ((start (point)))
          (dolist (command '(emacsvox-agent-shell-speak-response-overview
                             emacsvox-agent-shell-speak-last-response))
            (let ((wire (emacsvox-agent-shell-test--check-response-marks command)))
              (should-not (string-search "Unfinished" wire))
              (when (eq command 'emacsvox-agent-shell-speak-last-response)
                (should (string-search "again" wire))))
            (should (= (point) start))))
        (agent-shell--emit-event :event 'turn-complete :data '((:stop-reason . "cancelled")))
        (goto-char (point-min))
        (search-forward "again")
        (replace-match "Draft" t t)
        (let ((wire (emacsvox-agent-shell-test--check-response-marks
                     #'emacsvox-agent-shell-speak-last-response)))
          (should (string-search "again" wire))
          (should-not (string-match-p "Draft\\|Unfinished" wire)))
        (erase-buffer)
        (emacsvox-agent-shell-test--check-response-marks
         #'emacsvox-agent-shell-speak-response-overview)))))

(ert-deftest emacsvox-agent-shell-restored-response-keeps-its-own-speech-marks ()
  "Ignore a duplicate draft, failed text and interrupted turns on restore."
  (require 'emacsvox-test-speech)
  (dolist (rendered '(nil t))
    (save-window-excursion
      (emacsvox-agent-shell-test--with-current-session
        (switch-to-buffer (current-buffer))
        (let* ((inhibit-read-only t)
               (voice-lock-mode t)
               (words "Apple Pears Muted Mask Fern Lime.")
               (prompt (propertize "Test> " 'field 'prompt
                                   'font-lock-face 'comint-highlight-prompt))
               (end (propertize "\n<shell-maker-end-of-prompt>\n"
                                'shell-maker--marker t 'invisible t)))
          (put-text-property (point-min) (point-max) 'font-lock-face 'comint-highlight-prompt)
          (goto-char (point-max))
          (insert "First" end)
          (if rendered
              (progn
                (emacsvox-agent-shell-test--render-response-section
                 :namespace-id "one" :block-id "1-agent_message_chunk" :body words)
                (emacsvox-agent-shell-test--render-response-section
                 :namespace-id "one" :block-id "2-agent_message_chunk" :body "Pears again."))
            (insert words))
          (goto-char (point-max))
          (let ((limit (point)))
            (insert "\n" prompt "Second" end words
                    (propertize "\n<shell-maker-failed-command>\n"
                                'shell-maker--marker t 'invisible t)
                    prompt "Third" end "Interrupted")
            (when rendered
              (emacsvox-agent-shell-test--render-response-section
               :namespace-id "three" :block-id "1-agent_message_chunk" :body "Unfinished"))
            (goto-char (point-max))
            (insert (propertize "\n<shell-maker-interrupted-command>\n"
                                'shell-maker--marker t 'invisible t)
                    prompt words)
            (agent-shell--emit-event :event 'session-restored)
            (save-restriction
              (narrow-to-region (point-min) limit)
              (emacsvox-agent-shell-test--mark-words)))
          (let* ((start (point))
                 (wire (emacsvox-agent-shell-test--check-response-marks
                        #'emacsvox-agent-shell-speak-last-response)))
            (should-not (string-match-p "Interrupted\\|Unfinished" wire))
            (when rendered (should (string-search "again" wire)))
            (emacsvox-agent-shell-test--check-response-marks
             #'emacsvox-agent-shell-speak-response-overview)
            (should (= (point) start))))))))

(ert-deftest emacsvox-agent-shell-response-quoted-interruption-is-text ()
  "A literal marker in a response does not make the turn incomplete."
  (emacsvox-agent-shell-test--with-current-session
    (let ((words "Example <shell-maker-interrupted-command>"))
      (cl-letf (((symbol-function 'shell-maker-history)
                 (lambda () (list (cons "Question" words)))))
        (agent-shell--emit-event :event 'session-restored)
        (should (equal words emacsvox-agent-shell--last-completed-answer))))))

(ert-deftest emacsvox-agent-shell-full-level-keeps-all-response-fragments ()
  "Deliver adjacent answer sections once and keep intervening detail in order."
  (require 'emacsvox-test-speech)
  (dolist (method '(nil speak icon))
    (save-window-excursion
      (emacsvox-agent-shell-test--with-current-session
        (switch-to-buffer (current-buffer))
        (let ((emacsvox-agent-shell-signal-processing nil)
              (emacsvox-agent-shell-speak-thought-process method)
              (original (symbol-function 'emacsvox-aural-submit))
              policies)
          (agent-shell--emit-event :event 'input-submitted)
          (pcase-dolist (`(,id ,text)
                         '(("1-agent_message_chunk" "Apple Pears.")
                           ("2-agent_thought_chunk" "Orchid.")
                           ("3-agent_message_chunk" "Second.")
                           ("4-agent_message_chunk" "Third.")))
            (emacsvox-agent-shell-test--render-response-section
             :namespace-id "full" :block-id id :body text :create-new t))
          (emacsvox-agent-shell-test--mark-words)
          (cl-letf (((symbol-function 'emacsvox-aural-submit)
                     (lambda (text &rest args)
                       (when (eq (plist-get (plist-get args :facts) :role) 'agent-response)
                         (push (plist-get args :delivery-policy) policies))
                       (apply original text args))))
            (let* ((out (emacsvox-test--command-output
                         (lambda () (interactive)
                           (agent-shell--emit-event
                            :event 'turn-complete :data '((:stop-reason . "end_turn"))))))
                   (wire (car out)))
              (emacsvox-test--check-live-only out "Pears")
              (dolist (word '("Apple" "Second" "Third"))
                (should (= 2 (length (split-string wire word)))))
              (should (< (string-search "Apple" wire)
                         (string-search "Second" wire)
                         (string-search "Third" wire)))
              (if (eq method 'speak)
                  (should (< (string-search "Apple" wire)
                             (string-search "Orchid" wire)
                             (string-search "Second" wire)))
                (should-not (string-search "Orchid" wire)))
              (should (equal (nreverse policies)
                             (if method '(ordered replaceable) '(replaceable)))))))))))

(ert-deftest emacsvox-agent-shell-tool-only-turn-after-cancellation ()
  "A successful tool call cannot turn earlier partial text into an answer."
  (dolist (previous '(nil "Previous answer"))
    (emacsvox-agent-shell-test--with-current-session
      (setq-local emacsvox-agent-shell--last-completed-answer previous)
      (cl-letf (((symbol-function 'shell-maker-history)
                 (lambda () '(("Cancelled" . "Partial reply") ("Tool" . "")))))
        (emacsvox-agent-shell-test--capture-events
          (agent-shell--emit-event :event 'input-submitted)
          (emacsvox-agent-shell-test--render-response-section
           :namespace-id "cancelled" :block-id "1-agent_message_chunk"
           :body "Partial reply")
          (agent-shell--emit-event :event 'turn-complete :data '((:stop-reason . "cancelled")))
          (agent-shell--emit-event :event 'input-submitted)
          (emacsvox-agent-shell-test--render-response-section
           :namespace-id "tool" :block-id "tool-call" :body "Read document")
          (agent-shell--emit-event :event 'turn-complete :data '((:stop-reason . "end_turn"))))
        (dolist (command '(emacsvox-agent-shell-speak-last-response
                           emacsvox-agent-shell-speak-response-overview))
          (let ((speech (emacsvox-agent-shell-test--capture-events (funcall command))))
            (should (string-match-p (or previous "No agent response available")
                                    (cadr (assq 'speak speech))))))))))

(ert-deftest emacsvox-agent-shell-interrupt-confirms-only-dispatch ()
  "A declined or failed interrupt must never confirm a cancellation."
  (dolist (choice '(no yes error))
    (emacsvox-agent-shell-test--with-current-session
      (let ((agent-shell-confirm-interrupt t) sent)
        (map-put! agent-shell--state :client
                  (list (cons :process (get-buffer-process (current-buffer)))
                        (cons :notification-sender
                              (lambda (&rest args)
                                (when (eq choice 'error) (error "Send failed"))
                                (setq sent (map-elt (plist-get args :notification) :method))
                                nil))))
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) (not (eq choice 'no)))))
          (let ((events
                 (emacsvox-agent-shell-test--capture-events
                   (if (eq choice 'error)
                       (should-error (call-interactively #'agent-shell-interrupt))
                     (call-interactively #'agent-shell-interrupt)))))
            (should (equal sent (and (eq choice 'yes) "session/cancel")))
            (should (equal (cadr (assq 'speak events)) (and sent "Interrupt requested.")))))))))

(ert-deftest emacsvox-agent-shell-restored-responses-and-tool-speech ()
  "Read the newest restored answer and announce only newly arriving tools."
  ;; An unanswered third prompt leaves the second answer outside the
  ;; first and last turns that Agent Shell 1.1.5 restores by default.
  (pcase-dolist (`(,history ,ending ,expected)
                 '((full answered "Second saved answer.")
                   (full unanswered "Second saved answer.")
                   (first-last unanswered "First saved answer.")
                   (last unanswered "No agent response available.")
                   (full tools-only "No agent response available.")))
    (emacsvox-agent-shell-test--with-current-session
      (let ((agent-shell-session-restore-verbosity history)
            (emacsvox-agent-shell-tool-output-verbosity 'full)
            (emacsvox-agent-shell-speak-tool-calls t)
            (comint-last-input-start (copy-marker (point-min)))
            (comint-last-input-end (copy-marker (point-min)))
            spoken)
        (cl-labels
            ((message-chunk (kind text)
               `((sessionUpdate . ,kind) (content (type . "text") (text . ,text))))
             (tool-call (id)
               `((sessionUpdate . "tool_call") (toolCallId . ,id)
                 (title . "File read") (kind . "read") (status . "pending")))
             (notification (update)
               `((method . "session/update") (params (update . ,update)))))
          (map-put! agent-shell--state :supports-session-load t)
          (map-put! agent-shell--state :pending-restore (agent-shell--make-pending-restore))
          (dolist (update (append (list (message-chunk "user_message_chunk" "Read a file")
                                        (tool-call "saved-tool"))
                                  (unless (eq ending 'tools-only)
                                    (list (message-chunk "agent_message_chunk" "First saved answer.")
                                          (message-chunk "user_message_chunk" "Read another file")
                                          (message-chunk "agent_message_chunk" "Second saved answer.")))
                                  (when (eq ending 'unanswered)
                                    (list (message-chunk "user_message_chunk" "One more file")))))
            (agent-shell--append-restore-notification agent-shell--state (notification update)))
          (cl-letf (((symbol-function 'emacsvox-agent-shell--notify-event)
                     (lambda (text &rest _) (push text spoken))))
            (agent-shell--render-pending-restore agent-shell--state)
            (agent-shell--emit-event :event 'session-restored)
            (should-not spoken)
            (should (equal expected
                           (cadr (assq 'speak (emacsvox-agent-shell-test--capture-events
                                               (emacsvox-agent-shell-speak-last-response))))))
            (should (string-suffix-p expected
                                     (cadr (assq 'speak (emacsvox-agent-shell-test--capture-events
                                                         (emacsvox-agent-shell-speak-response-overview))))))
            (agent-shell--on-notification :state agent-shell--state
                                          :acp-notification (notification (tool-call "new-tool")))
            (should (equal spoken '("Tool pending: File read.")))))))))

(ert-deftest emacsvox-agent-shell-failed-startup-is-spoken-and-navigable ()
  "Both startup failure paths give one reason, recovery and an error block."
  (dolist (resuming '(nil t))
    (emacsvox-agent-shell-test--with-current-session
      (let ((emacsvox-agent-shell-signal-processing t)
            (emacsvox-agent-shell--speech-control-active t)
            (emacsvox-agent-shell-input-activation 'explicit)
            (recovery (if resuming "agent-shell-reload" "agent-shell-restart"))
            spoken)
        (emacsvox-agent-shell--input-sync)
        (cl-letf (((symbol-function 'emacsvox-agent-shell--deliver-announcement)
                   (lambda (_facts _occasion _icon text &rest _) (push text spoken))))
          (if resuming
              (progn
                (map-put! agent-shell--state :resume-session-id "saved")
                (agent-shell--fail-shell "Session unavailable"))
            (funcall (agent-shell--make-bootstrap-failure-handler
                      :state agent-shell--state :shell-buffer (current-buffer)
                      :failure "Could not start agent")
                     '((message . "Session unavailable")) nil)))
        (let ((emacsvox-agent-shell-input-activation 'automatic))
          (emacsvox-agent-shell--input-sync)
          (should buffer-read-only))
        (should (= (length spoken) 1))
        (dolist (text (list (car spoken)
                            (cadr (assq 'speak (emacsvox-agent-shell-test--capture-events
                                                (emacsvox-agent-shell-speak-header))))))
          (should (string-match-p "Session unavailable" text))
          (should (string-match-p recovery text)))
        (should (eq 'error (plist-get (emacsvox-agent-shell--block-location-in-direction
                                        'error 'backward (point-max)) :type)))))))

(ert-deftest emacsvox-agent-shell-sign-in-transitions-and-header ()
  "Announce each sign-in requirement once and keep account details private."
  (emacsvox-agent-shell-test--with-current-session
    (let ((emacsvox-agent-shell-signal-processing t) spoken)
      (cl-letf (((symbol-function 'emacsvox-agent-shell--deliver-announcement)
                 (lambda (_facts _occasion _icon text &rest _) (push text spoken))))
        (dolist (state '("unauthenticated" "unauthenticated" "authenticated" "unauthenticated"))
          (agent-shell--on-notification
           :state agent-shell--state :acp-notification
           `((method . "auth/status_update")
             (params (state . ,state) (accounts . [((label . "Example account"))]))))
          (let ((header (cadr (assq 'speak (emacsvox-agent-shell-test--capture-events
                                            (emacsvox-agent-shell-speak-header))))))
            (should (string-match-p (if (equal state "authenticated") "Signed in" "Sign-in required")
                                    header))
            (should-not (string-match-p "Example account" header)))))
      (should (equal spoken '("Agent sign-in required." "Agent sign-in required."))))))

(ert-deftest emacsvox-agent-shell-tool-output-only-processed-for-full-speech ()
  "Skip muted output processing and announce newly changed output once."
  (emacsvox-agent-shell-test--with-current-session
    (let ((event '((:data (:tool-call-id . "read")
                          (:tool-call (:title . "Read") (:status . "completed")
                                      (:output . "Finished reading")))))
          (extract (symbol-function 'emacsvox-agent-shell--tool-output-text))
          (extractions 0) spoken)
      (cl-letf (((symbol-function 'emacsvox-agent-shell--tool-output-text)
                 (lambda (content) (cl-incf extractions) (funcall extract content)))
                ((symbol-function 'emacsvox-agent-shell--notify-event)
                 (lambda (text &rest _) (push text spoken))))
        (dolist (settings '((nil full full) (t quiet full) (t full status) (t full summary)))
          (pcase-let ((`(,emacsvox-agent-shell-speak-tool-calls
                         ,emacsvox-agent-shell-speech-level
                         ,emacsvox-agent-shell-tool-output-verbosity) settings))
            (emacsvox-agent-shell--present-tool-update event)))
        (should (zerop extractions))
        (should (equal "completed" (gethash "read" emacsvox-agent-shell--tool-call-status-cache)))
        (let ((emacsvox-agent-shell-tool-output-verbosity 'full))
          (emacsvox-agent-shell--present-tool-update event)
          (should-not spoken)
          (let ((updated (copy-tree event)))
            (setf (alist-get :output (alist-get :tool-call (alist-get :data updated))) "Updated result")
            (dotimes (_ 2) (emacsvox-agent-shell--present-tool-update updated))))
        (should (equal spoken '("Tool completed: Read. Output: Updated result")))))))

(ert-deftest emacsvox-agent-shell-streaming-after-table-reuses-cell-positions ()
  "Keep the table index through trailing edits and rebuild displaced positions."
  (emacsvox-agent-shell-test--with-rendered-table
      "Intro\n| Name | Count |\n|---|---|\n| Apple | 2 |\nTail\n"
    (goto-char (point-min))
    (search-forward "Apple")
    (let* ((cell (point-marker))
           (table (emacsvox-agent-shell--rendered-table))
           (first (car (plist-get table :positions))))
      (goto-char (point-max)) (insert "More prose")
      (goto-char cell)
      (should (eq table (emacsvox-agent-shell--rendered-table)))
      (save-excursion (goto-char (point-min)) (insert "New\n"))
      (setq table (emacsvox-agent-shell--rendered-table))
      (should (= (+ first 4) (car (plist-get table :positions))))
      (save-restriction
        (narrow-to-region (car (plist-get table :region)) (cdr (plist-get table :region)))
        (should-not (eq table (emacsvox-agent-shell--rendered-table))))
      (let ((before (emacsvox-agent-shell--rendered-table)))
        (with-silent-modifications (put-text-property (1- (point)) (point) 'face 'bold))
        (save-excursion (goto-char (point-max)) (insert " again"))
        (should-not (eq before (emacsvox-agent-shell--rendered-table)))))))

(ert-deftest emacsvox-agent-shell-table-cell-decoding-keeps-independent-properties ()
  "Escapes of different widths keep their faces and leave source cells intact."
  (let* ((source (concat "A" (propertize "xx" 'agent-shell-markdown-escaped ?| 'face 'bold)
                         (propertize "x" 'agent-shell-markdown-escaped ?λ 'face 'italic) "Z"))
         (value (emacsvox-agent-shell--table-cell-value source)))
    (should (equal value "A||λZ"))
    (should (eq (get-text-property 2 'face value) 'bold))
    (should (eq (get-text-property 3 'face value) 'italic))
    (should-not (text-property-not-all 0 (length value) 'agent-shell-markdown-escaped nil value))
    (should (equal source "AxxxZ"))
    (should (eq (get-text-property 3 'agent-shell-markdown-escaped source) ?λ))))

(ert-deftest emacsvox-agent-shell-tool-output-ignores-empty-and-nontext-blocks ()
  "Empty or nontext ACP blocks must not recurse or suppress neighbouring text."
  (let ((max-lisp-eval-depth 200))
    (dolist (block '(nil ((type . "image")) ((content))
                         ((content . ((type . "image"))))))
      (should-not (emacsvox-agent-shell--tool-content-block-text block))))
  (should
   (equal (emacsvox-agent-shell--tool-output-text
           '[nil ((type . "image"))
             ((type . "content") (content . ((type . "text") (text . "Tests passed"))))])
          "Tests passed")))

(ert-deftest emacsvox-agent-shell-context-settings-binding ()
  "Context settings remain reachable through shell, viewport and contextual maps."
  (require 'emacsvox-keymap)
  (dolist (busy '(nil t))
    (dolist (mode '(agent-shell-mode agent-shell-viewport-view-mode agent-shell-viewport-edit-mode))
      (save-window-excursion
        (emacsvox-agent-shell-test--with-current-session
         (switch-to-buffer (current-buffer))
         (let ((major-mode mode))
           (use-local-map (symbol-value (intern (format "%s-map" mode))))
           (cl-letf (((symbol-function 'shell-maker-busy) (lambda () busy)))
             (emacsvox-agent-shell--table-navigation-setup)
             (should (eq (key-binding (kbd "C-e S")) 'emacsvox-settings-for-buffer))
             (dolist (map '(emacsvox-agent-shell--table-navigation-map
                            agent-shell-ui-fragment-map agent-shell-elicitation-map))
               (let ((overriding-local-map (symbol-value map)))
                 (should (eq (key-binding (kbd "C-e S")) 'emacsvox-settings-for-buffer)))))))))))

(defmacro emacsvox-agent-shell-test--with-explicit-input (&rest body)
  "Run BODY in a protected shell with an unfinished multiline draft."
  (declare (indent 0) (debug t))
  `(save-window-excursion
     (emacsvox-agent-shell-test--with-current-session
       (switch-to-buffer (current-buffer))
       (use-local-map agent-shell-mode-map)
       (insert "first line\nsecond line")
       (setq-local comint-accum-marker (copy-marker (agent-shell--prompt-input-start)))
       (set-marker (process-mark (get-buffer-process (current-buffer)))
                   (agent-shell--prompt-input-start))
       (buffer-enable-undo)
       (setq-local emacsvox-agent-shell-input-activation 'explicit)
       (emacsvox-agent-shell--table-navigation-setup)
       (emacsvox-agent-shell--input-setup)
       ,@body)))

(ert-deftest emacsvox-agent-shell-idle-commands-protect-inline-draft ()
  "An independent minibuffer prompt must never include the inline draft."
  (dolist (command '(agent-shell-prompt-steer agent-shell-prompt-queue))
    (dolist (editing '(nil t))
      (emacsvox-agent-shell-test--with-explicit-input
        (when editing
          (emacsvox-agent-shell-test--capture-events (emacsvox-agent-shell-edit-input)))
        (let ((contents (buffer-string)) (origin (point)) sent)
          (cl-letf (((symbol-function 'shell-maker-busy) #'ignore)
                    ((symbol-function 'agent-shell--prompt-queue-read)
                     (lambda (&rest _) "Independent instruction"))
                    ((symbol-function 'shell-maker-submit)
                     (lambda () (setq sent (agent-shell--prompt-input)))))
            (should-error (call-interactively command) :type 'user-error)
            (should-not sent)
            (should (equal-including-properties contents (buffer-string)))
            (should (= origin (point)))
            (should (eq editing emacsvox-agent-shell--input-editing))
            (should (eq buffer-read-only (not editing)))
            ;; Agent Shell trims the prompt reader's result, but submission
            ;; would still include indentation left at the live prompt.
            (let ((inhibit-read-only t))
              (agent-shell--clear-prompt-input)
              (goto-char (point-max))
              (insert "   \n"))
            (should-error (call-interactively command) :type 'user-error)
            (should-not sent)
            (should (equal (buffer-substring-no-properties
                            (agent-shell--prompt-input-start) (point-max)) "   \n"))
            (let ((inhibit-read-only t)) (agent-shell--clear-prompt-input))
            (call-interactively command)
            (should (equal sent "Independent instruction"))))))))

(ert-deftest emacsvox-agent-shell-viewport-submit-preserves-both-drafts ()
  "A separate viewport cannot submit an idle shell's live draft along with its own."
  (dolist (route '(close wait dismiss keep busy))
    (ert-info ((format "Viewport route %s" route))
      (emacsvox-agent-shell-test--with-explicit-input
        (let ((shell (current-buffer))
              (contents (buffer-string))
              (agent-shell-viewport-dismiss-on-send (eq route 'dismiss))
              (agent-shell-prefer-viewport-interaction (eq route 'wait))
              (agent-shell-busy-submit-default-function #'agent-shell-busy-submit-queue)
              (current-prefix-arg (and (memq route '(keep busy)) '(4))))
          (setq-local shell-maker--busy (eq route 'busy))
          (setf (alist-get :buffer-name (alist-get :agent-config agent-shell--state)) "Test")
          (with-temp-buffer
            (rename-buffer (concat (buffer-name shell) agent-shell-viewport--suffix))
            (setq major-mode 'agent-shell-viewport-edit-mode)
            (switch-to-buffer (current-buffer))
            (insert "Separate instruction")
            (goto-char 4)
            (cl-letf (((symbol-function 'shell-maker-submit)
                       (lambda () (ert-fail "Submitted an unrelated draft")))
                      ((symbol-function 'agent-shell--prompt-queue-echo) #'ignore))
              (if (eq route 'busy)
                  (progn
                    (emacsvox-agent-shell-test--capture-events
                      (call-interactively #'agent-shell-viewport-compose-send))
                    (should (string-blank-p (buffer-string)))
                    (should (equal (map-elt (buffer-local-value 'agent-shell--state shell)
                                            :pending-prompts)
                                   '("Separate instruction"))))
                (should-error (call-interactively #'agent-shell-viewport-compose-send)
                              :type 'emacsvox-agent-shell--draft-conflict)
                (should (eq major-mode 'agent-shell-viewport-edit-mode))
                (should (equal (buffer-string) "Separate instruction"))
                (should (= (point) 4)))))
          (should (equal-including-properties contents (buffer-string)))
          (should buffer-read-only))))))

(ert-deftest emacsvox-agent-shell-empty-prompt-reroute-preserves-input ()
  "Reroute queued input without opening a draft or bypassing upstream checks."
  (dolist (editing '(nil t))
    (dolist (outcome '(accepted cancelled failed changed-queue finished unsupported empty-queue))
      (ert-info ((format "editing %S, outcome %S" editing outcome))
        (emacsvox-agent-shell-test--with-explicit-input
          (let ((inhibit-read-only t))
            (delete-region (agent-shell--prompt-input-start) (point-max)))
          (when editing
            (emacsvox-agent-shell-test--capture-events (emacsvox-agent-shell-edit-input)))
          (setf (map-elt agent-shell--state :pending-prompts)
                (unless (eq outcome 'empty-queue) '("Earlier" "Latest")))
          (let ((agent-shell-busy-submit-default-function #'agent-shell-busy-submit-queue)
                (agent-shell-busy-submit-override-function #'agent-shell-busy-submit-steer)
                (agent-shell-busy-submit-reroute-function #'agent-shell-busy-submit-reroute-queue-to-steer)
                (contents (buffer-string)) (origin (point))
                (busy t) steered confirmation)
            (cl-letf (((symbol-function 'shell-maker-busy) (lambda () busy))
                      ((symbol-function 'agent-shell-steering-supported-p)
                       (lambda () (not (eq outcome 'unsupported))))
                      ((symbol-function 'y-or-n-p)
                       (lambda (question)
                         (setq confirmation question)
                         (pcase outcome
                           ('changed-queue (setf (map-elt agent-shell--state :pending-prompts)
                                                '("Replacement")))
                           ('finished (setq busy nil)))
                         (not (eq outcome 'cancelled))))
                      ((symbol-function 'agent-shell-experimental--send-steering)
                       (lambda (&rest args)
                         (when (eq outcome 'failed) (user-error "Steering failed"))
                         (setq steered (plist-get args :prompt)))))
              (should (eq (key-binding (kbd "M-RET")) 'agent-shell-submit-override))
              (emacsvox-agent-shell-test--capture-events
                (if (eq outcome 'accepted)
                    (call-interactively (key-binding (kbd "M-RET")))
                  (should-error (call-interactively (key-binding (kbd "M-RET")))
                                :type 'user-error))))
            (should (eq (not (null confirmation))
                        (not (memq outcome '(unsupported empty-queue)))))
            (should (equal steered (and (eq outcome 'accepted) "Latest")))
            (should (equal (map-elt agent-shell--state :pending-prompts)
                           (pcase outcome
                             ('accepted '("Earlier"))
                             ('changed-queue '("Replacement"))
                             ('empty-queue nil)
                             (_ '("Earlier" "Latest")))))
            (should (eq emacsvox-agent-shell--input-editing editing))
            (should (= origin (point)))
            (should (equal-including-properties contents (buffer-string)))))))))

(ert-deftest emacsvox-agent-shell-reroute-exception-keeps-drafts-protected ()
  "A draft, idle turn, disabled reroute or ordinary submit retains browse protection."
  (dolist (case '(draft idle disabled ordinary))
    (emacsvox-agent-shell-test--with-explicit-input
      (unless (eq case 'draft)
        (let ((inhibit-read-only t))
          (delete-region (agent-shell--prompt-input-start) (point-max))))
      (let ((contents (buffer-string))
            (agent-shell-busy-submit-reroute-function (unless (eq case 'disabled) #'ignore)))
        (cl-letf (((symbol-function 'shell-maker-busy) (lambda () (not (eq case 'idle))))
                  ((symbol-function 'y-or-n-p) (lambda (&rest _) (ert-fail "Unexpected confirmation")))
                  ((symbol-function 'agent-shell--busy-submit) (lambda (&rest _) (ert-fail "Draft submitted"))))
          (emacsvox-agent-shell-test--capture-events
            (should-error (call-interactively (if (eq case 'ordinary)
                                                 #'agent-shell-submit
                                               #'agent-shell-submit-override))
                          :type 'user-error)))
        (should-not emacsvox-agent-shell--input-editing)
        (should (equal-including-properties contents (buffer-string)))))))

(ert-deftest emacsvox-agent-shell-explicit-input-edit-and-browse ()
  "Activation preserves the draft; all navigation letters become literal in edit."
  (dolist (busy '(nil t))
    (emacsvox-agent-shell-test--with-explicit-input
      (cl-letf (((symbol-function 'shell-maker-busy) (lambda () busy)))
        (should buffer-read-only)
        (should (eq (key-binding (kbd "RET")) 'emacsvox-agent-shell-edit-input))
        (emacsvox-agent-shell-test--capture-events
          (execute-kbd-macro (kbd "RET")))
        (should emacsvox-agent-shell--input-editing)
        (should-not buffer-read-only)
        (let ((text "[]tThHkKuUlLeEjJnpS"))
          (emacsvox-agent-shell-test--capture-events (execute-kbd-macro text))
          (should (equal (agent-shell--prompt-input) (concat "first line\nsecond line" text))))
        (let ((draft (buffer-string)) (origin (point)))
          (emacsvox-agent-shell-test--capture-events
            (execute-kbd-macro (kbd "C-c e")))
          (should buffer-read-only)
          (should-not emacsvox-agent-shell--input-editing)
          (should (equal draft (buffer-string)))
          (should (= origin (point)))
          (emacsvox-agent-shell-test--capture-events
            (execute-kbd-macro (kbd "C-c i")))
          (should-not buffer-read-only)
          (should (equal draft (buffer-string)))
          (emacsvox-agent-shell-test--capture-events
            (execute-kbd-macro (kbd "C-x u")))
          (should (equal (buffer-string) (substring draft 0 -1))))))))

(ert-deftest emacsvox-agent-shell-explicit-input-beginning ()
  "M-< reaches the draft start without leaving editing or changing text."
  (dolist (busy '(nil t))
    (dolist (draft '("" "first line\nsecond line"))
      (emacsvox-agent-shell-test--with-explicit-input
        (cl-letf (((symbol-function 'shell-maker-busy) (lambda () busy)))
          (let ((inhibit-read-only t))
            (delete-region (agent-shell--prompt-input-start) (point-max))
            (insert draft))
          (emacsvox-agent-shell-test--capture-events
            (execute-kbd-macro (kbd "C-c i")))
          (let ((original (buffer-string)))
            (dotimes (_ 2)
              (let ((events (emacsvox-agent-shell-test--capture-events
                              (execute-kbd-macro (kbd "M-<")))))
                (should (= (point) (agent-shell--prompt-input-start)))
                (should emacsvox-agent-shell--input-editing)
                (should-not buffer-read-only)
                (should (member '(icon large-movement) events))
                (should (= 1 (length (seq-filter
                                     (lambda (event) (eq (car event) 'speak)) events))))
                (should-not (assq 'notify events))))
            (should (equal (buffer-string) original)))
          (emacsvox-agent-shell-test--capture-events
            (execute-kbd-macro "x"))
          (should (equal (agent-shell--prompt-input) (concat "x" draft)))
          (emacsvox-agent-shell-test--capture-events
            (execute-kbd-macro (kbd "C-c e M-<")))
          (should (= (point) (point-min)))
          (should-not emacsvox-agent-shell--input-editing))))))

(ert-deftest emacsvox-agent-shell-explicit-input-beginning-scope ()
  "Browsing, Automatic input and viewport editors retain upstream M-<."
  (dolist (map '(agent-shell-mode-map shell-maker-mode-map
                 agent-shell-viewport-view-mode-map agent-shell-viewport-edit-mode-map
                 agent-shell-ui-fragment-map agent-shell-list-edit-mode-map
                 agent-shell-elicitation-map))
    (should-not (commandp (lookup-key (symbol-value map) (kbd "M-<")))))
  (emacsvox-agent-shell-test--with-explicit-input
    (should (eq (key-binding (kbd "M-<")) 'beginning-of-buffer))
    (dolist (map '(agent-shell-elicitation-map
                   agent-shell-ui-fragment-map))
      (let ((overriding-local-map (symbol-value map)))
        (should (eq (key-binding (kbd "M-<")) 'beginning-of-buffer))))
    (setq-local emacsvox-agent-shell-input-activation 'automatic)
    (emacsvox-agent-shell--input-sync)
    (should (eq (key-binding (kbd "M-<")) 'beginning-of-buffer)))
  (dolist (mode '(agent-shell-viewport-view-mode agent-shell-viewport-edit-mode))
    (emacsvox-agent-shell-test--with-current-session
      (let ((major-mode mode))
        (use-local-map (symbol-value (intern (format "%s-map" mode))))
        (emacsvox-agent-shell--input-setup)
        (should (eq (key-binding (kbd "M-<")) 'beginning-of-buffer))))))

(ert-deftest emacsvox-agent-shell-explicit-input-prompt-label ()
  "Return activates the whole live prompt label without submitting its draft."
  (dolist (busy '(nil t))
    (dolist (key '("RET" "<return>"))
      (emacsvox-agent-shell-test--with-explicit-input
        (let* ((start (marker-position (car comint-last-prompt)))
               (end (agent-shell--prompt-input-start))
               (draft (agent-shell--prompt-input)))
          (cl-letf (((symbol-function 'shell-maker-busy) (lambda () busy))
                    ((symbol-function 'shell-maker-submit)
                     (lambda () (ert-fail "Activation submitted a draft"))))
            (cl-loop for position from start below end do
                     (goto-char position)
                     (should (eq (key-binding (kbd key)) 'emacsvox-agent-shell-edit-input))
                     (emacsvox-agent-shell-test--capture-events
                       (execute-kbd-macro (kbd key)))
                     (should emacsvox-agent-shell--input-editing)
                     (should-not buffer-read-only)
                     (should (= (point) (point-max)))
                     (should (equal draft (agent-shell--prompt-input)))
                     (emacsvox-agent-shell-test--capture-events
                       (execute-kbd-macro (kbd "C-c e")))))
          ;; Output below an old prompt must not make that label an input target.
          (let ((inhibit-read-only t))
            (goto-char (point-max))
            (insert (propertize "\nAgent output" 'field 'output)))
          (goto-char start)
          (should-not (agent-shell--prompt-input-start))
          (should-not (eq (key-binding (kbd key)) 'emacsvox-agent-shell-edit-input)))))))

(ert-deftest emacsvox-agent-shell-explicit-input-prompt-padding ()
  "Return activates adjoining prompt padding without taking transcript actions."
  (require 'agent-shell-chat-mode)
  (dolist (draft '("" "draft" "\n\n"))
    (dolist (key '("RET" "<return>"))
      (save-window-excursion
        (with-temp-buffer
          (emacsvox-agent-shell-test--insert-live-chat-input draft)
          (use-local-map agent-shell-mode-map)
          (setq-local emacsvox-agent-shell--speech-control-active t
                      emacsvox-agent-shell-input-activation 'explicit)
          (emacsvox-agent-shell--input-setup)
          (unwind-protect
              (progn
                (switch-to-buffer (current-buffer))
                (when (display-graphic-p) (redisplay t))
                ;; Up from input can land on the newline before the prompt.
                (goto-char (agent-shell--prompt-input-start))
                (emacsvox-agent-shell-test--capture-events
                  (execute-kbd-macro (kbd "<up>")))
                (let ((prompt (marker-position (car comint-last-prompt))))
                  (should (= (point) (1- prompt)))
                  (should (eq (key-binding (kbd key)) 'emacsvox-agent-shell-edit-input))
                  (emacsvox-agent-shell-test--capture-events
                    (execute-kbd-macro (kbd key)))
                  (should emacsvox-agent-shell--input-editing)
                  (should-not buffer-read-only)
                  (should (= (point) (point-max)))
                  (should (equal draft (buffer-substring-no-properties
                                       (agent-shell--prompt-input-start) (point-max))))
                  (emacsvox-agent-shell-test--capture-events
                    (execute-kbd-macro (kbd "C-c e")))
                  ;; The previous response and its line terminator stay outside.
                  (dolist (position (list (point-min) (- prompt 2)))
                    (goto-char position)
                    (should-not (eq (key-binding (kbd key))
                                    'emacsvox-agent-shell-edit-input)))
                  ;; A contextual action on a padding character still owns RET.
                  (let ((inhibit-read-only t))
                    (put-text-property (1- prompt) prompt 'keymap agent-shell-ui-fragment-map))
                  (goto-char (1- prompt))
                  (should (eq (key-binding (kbd "RET")) 'agent-shell-ui-toggle-fragment))
                  ;; The same space is not an activation target for a stale prompt.
                  (let ((inhibit-read-only t))
                    (remove-text-properties (1- prompt) prompt '(keymap nil))
                    (goto-char (point-max))
                    (insert (propertize "\nAgent output" 'field 'output)))
                  (goto-char (1- prompt))
                  (should-not (eq (key-binding (kbd key))
                                  'emacsvox-agent-shell-edit-input))))
            (emacsvox-agent-shell--input-cleanup)))))))

(ert-deftest emacsvox-agent-shell-explicit-input-horizontal-boundaries ()
  "Browsing crosses the input start and uses ordinary buffer-end feedback."
  (require 'agent-shell-chat-mode)
  (dolist (draft '("" "draft"))
    (save-window-excursion
      (with-temp-buffer
        (let* ((bounds (emacsvox-agent-shell-test--insert-live-chat-input draft))
               (start (car bounds))
               (end (cdr bounds))
               (original (buffer-string)))
          (use-local-map agent-shell-mode-map)
          (setq-local emacsvox-agent-shell--speech-control-active t
                      emacsvox-agent-shell-input-activation 'explicit)
          (emacsvox-agent-shell--input-setup)
          (unwind-protect
              (progn
                (switch-to-buffer (current-buffer))
                (when (display-graphic-p) (redisplay t))
                (dolist (editing '(nil t))
                  (when editing
                    (emacsvox-agent-shell-test--capture-events
                      (execute-kbd-macro (kbd "C-c i"))))
                  (dolist (key '("<left>" "C-b"))
                    (goto-char start)
                    (let ((events (emacsvox-agent-shell-test--capture-events
                                    (execute-kbd-macro (kbd key)))))
                      (if editing
                          (progn
                            (should (= (point) start))
                            (should (member '(speak "Beginning of input") events)))
                        (should (< (point) (marker-position (car comint-last-prompt))))
                        (should-not (member '(speak "Beginning of input") events)))))
                  (dolist (key '("<right>" "C-f"))
                    (when (and (not editing) (< start end))
                      (goto-char (1- end))
                      (let ((events (emacsvox-agent-shell-test--capture-events
                                      (execute-kbd-macro (kbd key)))))
                        (should (= (point) end))
                        (should-not (member '(speak "End of input") events))))
                    (goto-char end)
                    (let ((events
                           (emacsvox-agent-shell-test--capture-events
                             (if editing
                                 (execute-kbd-macro (kbd key))
                               (should-error (execute-kbd-macro (kbd key))
                                             :type 'end-of-buffer)))))
                      (should (= (point) end))
                      (if editing
                          (should (member '(speak "End of input") events))
                        (should-not (member '(speak "End of input") events)))))
                  (should (eq emacsvox-agent-shell--input-editing editing))
                  (should (eq buffer-read-only (not editing)))
                  (should (equal (buffer-string) original))))
            (emacsvox-agent-shell--input-cleanup)))))))

(ert-deftest emacsvox-agent-shell-explicit-input-word-boundaries ()
  "Word browsing crosses live input fields without changing the draft."
  (require 'emacsvox-advice)
  (require 'agent-shell-chat-mode)
  (dolist (draft '("" "first second"))
    (save-window-excursion
      (with-temp-buffer
        (let* ((bounds (emacsvox-agent-shell-test--insert-live-chat-input draft))
               (start (car bounds))
               (end (cdr bounds))
               (current-prefix-arg nil)
               (prefix-arg nil))
          ;; Shell Maker marks the response and prompt as one output field.
          (put-text-property (point-min) start 'field 'output)
          (use-local-map agent-shell-mode-map)
          (setq-local emacsvox-agent-shell--speech-control-active t
                      emacsvox-agent-shell-input-activation 'explicit)
          (emacsvox-agent-shell--input-setup)
          (unwind-protect
              (let ((original (buffer-string)))
                (switch-to-buffer (current-buffer))
                (when (display-graphic-p) (redisplay t))
                (should (eq (key-binding (kbd "M-b")) 'backward-word))
                (should (eq (key-binding (kbd "M-f")) 'forward-word))
                (dolist (key '("M-b M-b" "C-u 2 M-b" "C-u -2 M-f"))
                  (goto-char start)
                  (let ((events (emacsvox-agent-shell-test--capture-events
                                  (execute-kbd-macro (kbd key)))))
                    (should (looking-at "response"))
                    (should (member '(speak "response") events))))
                (dolist (key '("C-u 4 M-f" "C-u -4 M-b"))
                  (goto-char (point-min))
                  (emacsvox-agent-shell-test--capture-events
                    (execute-kbd-macro (kbd key)))
                  (should (> (point) (marker-position (car comint-last-prompt))))
                  (should (<= start (point) end))
                  (when (> end start) (should (> (point) start))))
                ;; Native field protection still applies to programmatic calls.
                (goto-char start)
                (backward-word 2)
                (should (= (point) start))
                (should-not emacsvox-agent-shell--input-editing)
                (should buffer-read-only)
                (should (equal (buffer-string) original))
                ;; Activating editing retains the same protection at the edge.
                (emacsvox-agent-shell-test--capture-events
                  (execute-kbd-macro (kbd "C-c i")))
                (dolist (key '("M-b" "C-u 2 M-b" "C-u -2 M-f"))
                  (goto-char start)
                  (emacsvox-agent-shell-test--capture-events
                    (execute-kbd-macro (kbd key)))
                  (should (= (point) start))
                  (should emacsvox-agent-shell--input-editing)
                  (should-not buffer-read-only))
                (should (equal (buffer-string) original)))
            (emacsvox-agent-shell--input-cleanup)))))))

(ert-deftest emacsvox-agent-shell-word-fields-outside-browsing ()
  "Word commands preserve field protection outside explicit shell browsing."
  (require 'emacsvox-advice)
  (dolist (mode '(fundamental-mode agent-shell-mode))
    (save-window-excursion
      (with-temp-buffer
        (insert (propertize "output " 'field 'output 'rear-nonsticky t))
        (let ((start (point)))
          (insert "draft")
          (setq major-mode mode)
          (use-local-map (make-sparse-keymap))
          (setq-local emacsvox-agent-shell--speech-control-active t
                      emacsvox-agent-shell-input-activation 'automatic)
          (switch-to-buffer (current-buffer))
          (goto-char start)
          (emacsvox-agent-shell-test--capture-events
            (execute-kbd-macro (kbd "M-b")))
          (should (= (point) start)))))))

(ert-deftest emacsvox-agent-shell-explicit-input-graphical-prompt-label ()
  "Return activates real chat label rows reached through vertical navigation."
  (skip-unless (display-graphic-p))
  (require 'agent-shell-chat-mode)
  (dolist (draft '("" "draft" "first\nsecond"))
    (save-window-excursion
      (with-temp-buffer
        (emacsvox-agent-shell-test--insert-live-chat-input draft)
        (use-local-map agent-shell-mode-map)
        (setq-local emacsvox-agent-shell--speech-control-active t
                    emacsvox-agent-shell-input-activation 'explicit)
        (emacsvox-agent-shell--input-setup)
        (unwind-protect
            (progn
              (switch-to-buffer (current-buffer))
              (goto-char (point-min))
              (redisplay t)
              (let ((start (marker-position (car comint-last-prompt)))
                    (input-start (agent-shell--prompt-input-start)))
                (cl-loop repeat 5 while (< (point) start) do
                         (emacsvox-agent-shell-test--capture-events
                           (execute-kbd-macro (kbd "<down>"))))
                (should (<= start (point)))
                (should (< (point) input-start))
                (should (pos-visible-in-window-p (point)))
                (emacsvox-agent-shell-test--capture-events
                  (execute-kbd-macro (kbd "RET"))))
              (should emacsvox-agent-shell--input-editing)
              (should-not buffer-read-only)
              (should (= (point) (point-max)))
              (should (equal draft (or (agent-shell--prompt-input) ""))))
          (emacsvox-agent-shell--input-cleanup))))))

(ert-deftest emacsvox-agent-shell-explicit-input-navigation ()
  "Bare response and prompt keys navigate from a protected live draft."
  (dolist (key '("J" "U" "[" "t"))
    (emacsvox-agent-shell-test--with-explicit-input
      (let ((draft (buffer-string)) selected)
        (cl-letf (((symbol-function 'emacsvox-agent-shell--select-and-jump-block)
                   (lambda (&rest _) (setq selected t)))
                  ((symbol-function 'emacsvox-agent-shell--jump-block-of-type)
                   (lambda (&rest _) (setq selected t)))
                  ((symbol-function 'emacsvox-agent-shell--activate-block-repeat-map) #'ignore))
          (emacsvox-agent-shell-test--capture-events
            (execute-kbd-macro (kbd key))))
        (should selected)
        (should (equal draft (buffer-string)))))))

(ert-deftest emacsvox-agent-shell-response-boundary-preserves-explicit-input ()
  "A failed j reaches the draft end; J returns to the last answer in browse."
  (require 'agent-shell-chat-mode)
  (dolist (busy '(nil t))
    (dolist (draft '("" "first line\nsecond line"))
      (save-window-excursion
        (emacsvox-agent-shell-test--with-semantic-blocks
          (goto-char (point-max))
          (let ((inhibit-read-only t))
            (emacsvox-agent-shell-test--insert-live-chat-input draft))
          (switch-to-buffer (current-buffer))
          (use-local-map agent-shell-mode-map)
          (setq-local emacsvox-agent-shell--speech-control-active t
                      emacsvox-agent-shell-input-activation 'explicit)
          (emacsvox-agent-shell--input-setup)
          (unwind-protect
              (cl-letf (((symbol-function 'shell-maker-busy) (lambda () busy))
                        ((symbol-function 'set-transient-map) #'ignore))
                (let ((source (buffer-string)))
                  (emacsvox-agent-shell-test--capture-events
                    (execute-kbd-macro (kbd "J")))
                  (let ((last-response (point)))
                    (should (< last-response (agent-shell--prompt-input-start)))
                    (dotimes (_ 2)
                      (let ((events (emacsvox-agent-shell-test--capture-events
                                      (execute-kbd-macro (kbd "j")))))
                        (should (member '(speak "No later agent response block.") events))
                        (should (= (point) (point-max)))
                        (should-not emacsvox-agent-shell--input-editing)
                        (should buffer-read-only)))
                    (let ((events (emacsvox-agent-shell-test--capture-events
                                    (execute-kbd-macro (kbd "J")))))
                      (should (member '(speak "Second answer") events))
                      (should (= (point) last-response))))
                  (should (equal draft (or (agent-shell--prompt-input) "")))
                  (should (equal-including-properties source (buffer-string)))))
            (emacsvox-agent-shell--input-cleanup)))))))

(ert-deftest emacsvox-agent-shell-explicit-input-protects-paste-and-deletion ()
  "Browsing rejects ordinary edits; input activation restores those operations."
  (emacsvox-agent-shell-test--with-explicit-input
    (let ((draft (buffer-string)) (kill-ring '("pasted")))
      (should-error (insert "x") :type 'buffer-read-only)
      (should-error (call-interactively #'yank) :type 'buffer-read-only)
      (should-error (delete-char -1) :type 'buffer-read-only)
      (should (equal draft (buffer-string)))
      (emacsvox-agent-shell-test--capture-events
        (execute-kbd-macro (kbd "C-c i C-y")))
      (should (string-suffix-p "pasted" (agent-shell--prompt-input))))))

(ert-deftest emacsvox-agent-shell-explicit-input-leaves-and-resumes-draft ()
  "Multiline movement keeps editing; leaving input returns to browsing."
  (emacsvox-agent-shell-test--with-explicit-input
    (emacsvox-agent-shell-test--capture-events
      (execute-kbd-macro (kbd "C-c i C-p")))
    (should emacsvox-agent-shell--input-editing)
    (emacsvox-agent-shell-test--capture-events
      (execute-kbd-macro (kbd "M-x beginning-of-buffer RET")))
    (should-not emacsvox-agent-shell--input-editing)
    (should buffer-read-only)
    (emacsvox-agent-shell-test--capture-events
      (execute-kbd-macro (kbd "M->")))
    (should-not emacsvox-agent-shell--input-editing)
    (emacsvox-agent-shell-test--capture-events
      (execute-kbd-macro (kbd "C-c i")))
    (should emacsvox-agent-shell--input-editing)
    (should (equal (agent-shell--prompt-input) "first line\nsecond line"))))

(ert-deftest emacsvox-agent-shell-explicit-input-queue-and-rejection ()
  "Rejected input remains editable; successfully queued input returns to browsing."
  (emacsvox-agent-shell-test--with-explicit-input
    (emacsvox-agent-shell-test--capture-events
      (execute-kbd-macro (kbd "RET")))
    (let ((draft (agent-shell--prompt-input))
          (agent-shell-busy-submit-default-function 'agent-shell-busy-submit-queue))
      (cl-letf (((symbol-function 'shell-maker-busy) (lambda () t))
                ((symbol-function 'agent-shell--busy-submit)
                 (lambda (&rest _) (user-error "Submission rejected"))))
        (should-error (call-interactively #'agent-shell-submit) :type 'user-error))
      (should emacsvox-agent-shell--input-editing)
      (should-not buffer-read-only)
      (should (equal draft (agent-shell--prompt-input)))
      (cl-letf (((symbol-function 'shell-maker-busy) (lambda () t))
                ((symbol-function 'agent-shell--prompt-queue-echo) #'ignore))
        (emacsvox-agent-shell-test--capture-events
          (call-interactively #'agent-shell-submit)))
      (should (equal (car (map-elt agent-shell--state :pending-prompts)) draft))
      (should-not (agent-shell--prompt-input))
      (should-not emacsvox-agent-shell--input-editing)
      (should buffer-read-only))))

(ert-deftest emacsvox-agent-shell-explicit-input-output-and-context ()
  "Streaming and inserted context preserve a protected draft and browse state."
  (emacsvox-agent-shell-test--with-explicit-input
    (let ((draft (agent-shell--prompt-input)))
      (emacsvox-agent-shell-test--capture-events
        (agent-shell--update-text :state agent-shell--state :block-id "stream"
                                  :text "Streaming answer\n" :create-new t))
      (should (string-match-p "Streaming answer" (buffer-string)))
      (should (equal draft (agent-shell--prompt-input)))
      (agent-shell--insert-to-shell-buffer :shell-buffer (current-buffer)
                                          :text "Source context" :no-focus t)
      (should (string-prefix-p draft (agent-shell--prompt-input)))
      (should (string-suffix-p "Source context" (agent-shell--prompt-input)))
      (should buffer-read-only)
      (should-not emacsvox-agent-shell--input-editing))))

(ert-deftest emacsvox-agent-shell-explicit-input-table-and-permission-actions ()
  "Browse protection preserves real table keys and permission button activation."
  (emacsvox-agent-shell-test--with-explicit-input
    (let ((draft (agent-shell--prompt-input)) acted)
      (emacsvox-agent-shell-test--capture-events
        (agent-shell--update-fragment
         :state agent-shell--state :block-id "table" :create-new t :expanded t
         :body "| Name | Count |\n|---|---|\n| Apple | 2 |\n"))
      (goto-char (point-min))
      (emacsvox-agent-shell-test--capture-events
        (execute-kbd-macro (kbd "t")))
      (should emacsvox-agent-shell--table-navigation-active)
      (should (eq (key-binding (kbd "k r")) 'emacsvox-agent-shell-table-copy-row))
      (emacsvox-agent-shell-test--capture-events
        (execute-kbd-macro (kbd "q C-c i C-c e")))
      (should-not emacsvox-agent-shell--table-navigation-active)
      (should (equal draft (agent-shell--prompt-input)))
      (let ((inhibit-read-only t))
        (goto-char (point-min))
        (insert-before-markers
         (agent-shell--make-permission-button
          :text "Allow" :help "Allow" :action (lambda () (interactive) (setq acted t)))
         "\n"))
      (goto-char (point-min))
      (emacsvox-agent-shell-test--capture-events
        (execute-kbd-macro (kbd "RET")))
      (should acted)
      (should buffer-read-only)
      (should-not emacsvox-agent-shell--input-editing)
      (should (equal draft (agent-shell--prompt-input))))))

(ert-deftest emacsvox-agent-shell-explicit-input-submit-requires-activation ()
  "Override submission cannot send a browse-protected draft accidentally."
  (emacsvox-agent-shell-test--with-explicit-input
    (let ((draft (agent-shell--prompt-input)))
      (should-error (call-interactively #'agent-shell-submit) :type 'user-error)
      (let ((this-command 'agent-shell-submit-override))
        (should-error (call-interactively #'agent-shell-submit-override) :type 'user-error))
      (should (equal draft (agent-shell--prompt-input)))
      (should buffer-read-only))))

(ert-deftest emacsvox-agent-shell-explicit-input-setting-and-cleanup ()
  "Changing preferences releases only owned protection and preserves drafts."
  (emacsvox-agent-shell-test--with-explicit-input
    (let ((draft (buffer-string)))
      (setq-local emacsvox-agent-shell-input-activation 'automatic)
      (emacsvox-agent-shell--input-sync)
      (should-not buffer-read-only)
      (should-not emacsvox-agent-shell--input-active)
      (should (equal (buffer-string) draft))
      (setq-local emacsvox-agent-shell-input-activation 'explicit)
      (emacsvox-agent-shell--input-sync)
      (should buffer-read-only)
      (emacsvox-agent-shell--input-cleanup)
      (should-not buffer-read-only)
      (should-not emacsvox-agent-shell--input-active)
      (should (equal (buffer-string) draft))
      ;; Existing read-only ownership must survive our setup and teardown.
      (setq buffer-read-only t)
      (emacsvox-agent-shell--input-setup)
      (emacsvox-agent-shell--input-cleanup)
      (should buffer-read-only))))

(ert-deftest emacsvox-agent-shell-explicit-input-programmatic-submit ()
  "Programmatic submission does not inherit the last keyboard command's guard."
  (emacsvox-agent-shell-test--with-explicit-input
    (let ((this-command 'agent-shell-submit-override))
      (emacsvox-agent-shell-test--capture-events
        (should
         (eq 'submitted
             (emacsvox-agent-shell--input-submit-around
              (lambda () (agent-shell--clear-prompt-input) 'submitted)))))
      (should-not (agent-shell--prompt-input))
      (should buffer-read-only))))

(ert-deftest emacsvox-agent-shell-explicit-input-submit-feedback ()
  "Interactive sends report their outcome without a trailing browse announcement."
  (dolist (route '(submitted queued steered))
    (emacsvox-agent-shell-test--with-explicit-input
      (emacsvox-agent-shell-test--capture-events
        (execute-kbd-macro (kbd "RET")))
      (let ((agent-shell-busy-submit-default-function
             (if (eq route 'steered)
                 (lambda (&rest _) (emacsvox-agent-shell--steering-sent-after))
               'agent-shell-busy-submit-queue))
            (emacsvox-agent-shell-input-state-feedback 'earcon))
        (cl-letf (((symbol-function 'shell-maker-busy)
                   (lambda () (not (eq route 'submitted))))
                  ((symbol-function 'agent-shell-status)
                   (lambda (&rest _) (if (eq route 'submitted) 'ready 'busy)))
                  ((symbol-function 'shell-maker-submit)
                   (lambda () (agent-shell--clear-prompt-input)))
                  ((symbol-function 'agent-shell--prompt-queue-echo) #'ignore))
          (let ((events (emacsvox-agent-shell-test--capture-events
                          (execute-kbd-macro (kbd "RET")))))
            (should (equal (seq-filter (lambda (event) (eq (car event) 'speak)) events)
                           (list (list 'speak (pcase route
                                               ('queued "Prompt queued.")
                                               ('steered "Steering sent.")
                                               (_ "Prompt submitted."))))))
            (should buffer-read-only)
            (should-not emacsvox-agent-shell--input-editing)
            (should-not (agent-shell--prompt-input))))))))

(ert-deftest emacsvox-agent-shell-explicit-input-feedback-choices ()
  "State feedback follows the local speech/earcon choice without changing drafts."
  (dolist (style '(speech earcon both))
    (emacsvox-agent-shell-test--with-explicit-input
      (setq-local emacsvox-agent-shell-input-state-feedback style)
      (let ((draft (agent-shell--prompt-input)))
        (dolist (entry '(("RET" "Editing" agent-input-on)
                         ("C-c e" "Browsing" agent-input-off)))
          (should
           (equal
            (seq-remove
             (lambda (event) (equal event '(message "")))
             (emacsvox-agent-shell-test--capture-events
               (execute-kbd-macro (kbd (car entry)))))
            (append (when (memq style '(earcon both))
                      (list (list 'icon (nth 2 entry))))
                    (when (memq style '(speech both))
                      (list (list 'speak (nth 1 entry))))))))
        (should (equal draft (agent-shell--prompt-input)))))))

(ert-deftest emacsvox-agent-shell-explicit-input-queue-drains-with-draft ()
  "Automatic queue processing can set aside and restore a protected draft."
  (emacsvox-agent-shell-test--with-explicit-input
    (let ((draft (agent-shell--prompt-input)) sent)
      (map-put! agent-shell--state :pending-prompts '("Queued prompt"))
      (cl-letf (((symbol-function 'shell-maker-busy) #'ignore)
                ((symbol-function 'shell-maker-submit)
                 (lambda ()
                   (setq sent (agent-shell--prompt-input))
                   (agent-shell--clear-prompt-input))))
        (emacsvox-agent-shell-test--capture-events
          (agent-shell--prompt-queue-process-next)))
      (should (equal sent "Queued prompt"))
      (should (equal draft (agent-shell--prompt-input)))
      (should buffer-read-only)
      (should-not emacsvox-agent-shell--input-editing))))

(ert-deftest emacsvox-agent-shell-queue-keeps-editing-position ()
  "Starting queued input preserves indentation, properties and the edit position."
  (emacsvox-agent-shell-test--with-explicit-input
    (emacsvox-agent-shell-test--capture-events (emacsvox-agent-shell-edit-input))
    (goto-char (agent-shell--prompt-input-start))
    (insert "   ")
    (goto-char (point-max))
    (insert (propertize " attachment" 'agent-shell-region-id 3) "  \n")
    (backward-char 7)
    (let ((agent-shell-persistent-prompt-enabled t)
          (draft (buffer-substring (agent-shell--prompt-input-start) (point-max))))
      (map-put! agent-shell--state :pending-prompts '("Queued prompt"))
      (cl-letf (((symbol-function 'shell-maker-busy) #'ignore)
                ((symbol-function 'shell-maker-submit)
                 (lambda ()
                   (should (equal (agent-shell--take-prompt-input) "Queued prompt"))
                   (agent-shell--emit-event :event 'input-submitted))))
        (emacsvox-agent-shell-test--capture-events
          (agent-shell--prompt-queue-process-next)))
      (should (equal-including-properties
               draft (buffer-substring (agent-shell--prompt-input-start) (point-max))))
      (should (= (point) (- (point-max) 7)))
      (should emacsvox-agent-shell--input-editing)
      (should-not buffer-read-only))))

(ert-deftest emacsvox-agent-shell-queue-resume-protects-drafts ()
  "Keep both the queue and draft if a prompt cannot start."
  (dolist (persistent '(nil t))
    (emacsvox-agent-shell-test--with-explicit-input
      (let ((agent-shell-persistent-prompt-enabled persistent)
            (agent-shell-prompt-queue-merge t)
            (draft (buffer-string))
            (origin (point))
            (pending '("Queued prompt" "Another"))
            submitted)
        (map-put! agent-shell--state :pending-prompts pending)
        (cl-letf (((symbol-function 'shell-maker-busy) #'ignore)
                  ((symbol-function 'shell-maker-submit)
                   (lambda ()
                     (setq submitted (agent-shell--prompt-input))
                     (user-error "Submission rejected"))))
          (if persistent
              (should-error (call-interactively #'agent-shell-prompt-queue-resume) :type 'user-error)
            (let ((events (emacsvox-agent-shell-test--capture-events
                            (call-interactively #'agent-shell-prompt-queue-resume))))
              (should (string-match-p "Queue paused.*inline draft" (cadr (assq 'notify events)))))))
        (should (equal submitted (and persistent "Queued prompt\n\nAnother")))
        (should (equal (map-elt agent-shell--state :pending-prompts) pending))
        (should (equal-including-properties draft (buffer-string)))
        (should (= (point) origin))
        (should buffer-read-only)))))

(ert-deftest emacsvox-agent-shell-queue-error-after-submission ()
  "Recover a draft after a late error without requeuing submitted input."
  (emacsvox-agent-shell-test--with-explicit-input
    (let ((agent-shell-persistent-prompt-enabled t)
          (agent-shell-prompt-queue-merge nil)
          (draft (agent-shell--prompt-input)))
      (map-put! agent-shell--state :pending-prompts '("First" "Second"))
      (cl-letf (((symbol-function 'shell-maker-busy) #'ignore)
                ((symbol-function 'shell-maker-submit)
                 (lambda ()
                   (should (equal (agent-shell--take-prompt-input) "First"))
                   (agent-shell--emit-event :event 'input-submitted)
                   (user-error "Error after submission"))))
        (emacsvox-agent-shell-test--capture-events
          (should-error (call-interactively #'agent-shell-prompt-queue-resume)
                        :type 'user-error)))
      (should (equal (map-elt agent-shell--state :pending-prompts) '("Second")))
      (should (equal (agent-shell--prompt-input) draft))
      (should buffer-read-only))))

(ert-deftest emacsvox-agent-shell-steering-fallback-protects-draft ()
  "A steer that needs a later idle submission cannot consume live input."
  (emacsvox-agent-shell-test--with-explicit-input
    (let ((draft (buffer-string)) callback)
      (cl-letf (((symbol-function 'acp-send-request)
                 (lambda (&rest args) (setq callback (plist-get args :on-success))))
                ((symbol-function 'agent-shell--prompt-content-blocks) (lambda (_) []))
                ((symbol-function 'shell-maker-busy) #'ignore)
                ((symbol-function 'shell-maker-submit)
                 (lambda () (ert-fail "Submitted an unrelated draft"))))
        (emacsvox-agent-shell-test--capture-events
          (agent-shell-experimental--send-steering :state agent-shell--state :prompt "Separate"))
        (let ((events (emacsvox-agent-shell-test--capture-events
                        (funcall callback '((outcome . "promptRequired"))))))
          (should (string-match-p "not sent.*inline draft" (cadr (assq 'notify events))))
          (should (equal-including-properties draft (buffer-string))))))))

(ert-deftest emacsvox-agent-shell-explicit-input-arrow-exit-cue ()
  "Arrowing out cues browsing once without replacing destination speech."
  (dolist (style '(speech earcon both))
    (emacsvox-agent-shell-test--with-explicit-input
      (let ((inhibit-read-only t))
        (save-excursion
          (goto-char (point-min))
          (insert-before-markers "Previous response\n\n")))
      (setq-local emacsvox-agent-shell-input-state-feedback style)
      (emacsvox-agent-shell-test--capture-events
        (execute-kbd-macro (kbd "RET")))
      (let* ((draft (agent-shell--prompt-input))
             (expected (if (memq style '(earcon both)) 1 0))
             submissions
             (events
              (emacsvox-agent-shell-test--capture-events
                (let ((submit (symbol-function 'emacsvox-aural-submit-actions)))
                  (cl-letf (((symbol-function 'emacsvox-aural-submit-actions)
                             (lambda (&rest arguments)
                               ;; The blank destination can have its own line cue.
                               (when (memq 'agent-input-state-changed
                                           (plist-get (plist-get arguments :facts) :events))
                                 (push arguments submissions))
                               (apply submit arguments))))
                    (execute-kbd-macro (kbd "<up>"))
                    (should emacsvox-agent-shell--input-editing)
                    (should-not submissions)
                    (execute-kbd-macro (kbd "<up>"))
                    (should-not emacsvox-agent-shell--input-editing)
                    ;; Further navigation must not repeat the exit cue.
                    (execute-kbd-macro (kbd "<down>")))))))
        (should buffer-read-only)
        (should (equal draft (agent-shell--prompt-input)))
        (should-not (member '(speak "Browsing") events))
        (should (= (cl-count '(notify-icon agent-input-off) events :test #'equal) expected))
        (should (= (length submissions) expected))
        (dolist (submission submissions)
          (should (eq (plist-get submission :lane) 'notification))
          (should (eq (plist-get submission :interruption-policy) 'none))
          (should (eq (plist-get submission :delivery-policy) 'ordered)))))))

(ert-deftest emacsvox-agent-shell-explicit-input-compose-transfers-draft ()
  "Opening the dedicated editor transfers a protected draft without sending it."
  (emacsvox-agent-shell-test--with-explicit-input
    (let ((draft (agent-shell--prompt-input)) transferred)
      (cl-letf (((symbol-function 'agent-shell--shell-buffer)
                 (lambda (&rest _) (current-buffer)))
                ((symbol-function 'agent-shell-viewport--buffer) #'ignore)
                ((symbol-function 'agent-shell-viewport--show-buffer)
                 (lambda (&rest args) (setq transferred (plist-get args :override)))))
        (emacsvox-agent-shell-test--capture-events
          (call-interactively #'agent-shell-prompt-compose)))
      (should (equal transferred draft))
      (should-not (agent-shell--prompt-input))
      (should buffer-read-only)
      (should-not emacsvox-agent-shell--input-editing))))

(ert-deftest emacsvox-agent-shell-explicit-input-graphical-wrapping ()
  "Real wrapped input keeps edit state while browsing remains explicit."
  (skip-unless (display-graphic-p))
  (emacsvox-agent-shell-test--with-explicit-input
    (emacsvox-agent-shell-test--capture-events
      (execute-kbd-macro (kbd "RET")))
    (visual-line-mode 1)
    (insert (make-string (* 3 (window-body-width)) ?x))
    (redisplay t)
    (let ((origin (point)) (draft (agent-shell--prompt-input)))
      (emacsvox-agent-shell-test--capture-events
        (execute-kbd-macro (kbd "<up>")))
      (should (< (point) origin))
      (should emacsvox-agent-shell--input-editing)
      (emacsvox-agent-shell-test--capture-events
        (execute-kbd-macro (kbd "C-c e M->")))
      (should buffer-read-only)
      (should-not emacsvox-agent-shell--input-editing)
      (should (string-match-p "Agent browse" (format-mode-line minor-mode-alist)))
      (emacsvox-agent-shell-test--capture-events
        (execute-kbd-macro (kbd "RET")))
      (should (string-match-p "Agent edit" (format-mode-line minor-mode-alist)))
      (should (equal draft (agent-shell--prompt-input))))))

(ert-deftest emacsvox-agent-shell-explicit-input-spoken-state ()
  "Prompt reading stays concise while retaining the agent's busy state."
  (emacsvox-agent-shell-test--with-explicit-input
    (let ((emacsvox-agent-shell--chat-label-context
           '(:text "Me" :category agent-shell-chat-me :editable t)))
      (cl-letf (((symbol-function 'agent-shell-status) (lambda (&rest _) 'busy)))
        (should (equal (emacsvox-agent-shell--add-chat-label-for-speech "Draft")
                       "Input. Agent busy. Draft"))
        (emacsvox-agent-shell-test--capture-events
          (execute-kbd-macro (kbd "RET")))
        (should (equal (emacsvox-agent-shell--add-chat-label-for-speech "Draft")
                       "Input. Agent busy. Draft")))
      (cl-letf (((symbol-function 'agent-shell-status) (lambda (&rest _) 'ready)))
        (should (equal (emacsvox-agent-shell--add-chat-label-for-speech "") "Input."))
        (should (equal (emacsvox-agent-shell--add-chat-label-for-speech "Draft")
                       "Input. Draft"))))))

(ert-deftest emacsvox-agent-shell-explicit-input-global-binding-restoration ()
  "The explicit input key overrides Org's global link key only in its scope."
  (let ((original (lookup-key global-map (kbd "C-c i"))))
    (unwind-protect
        (progn
          (define-key global-map (kbd "C-c i") #'org-insert-link)
          (emacsvox-agent-shell-test--with-explicit-input
            (should (eq (key-binding (kbd "C-c i")) 'emacsvox-agent-shell-edit-input))
            (setq-local emacsvox-agent-shell-input-activation 'automatic)
            (emacsvox-agent-shell--input-sync)
            (should (eq (key-binding (kbd "C-c i")) 'org-insert-link))
            (setq-local emacsvox-agent-shell-input-activation 'explicit)
            (emacsvox-agent-shell--input-sync)
            (emacsvox-agent-shell--input-cleanup)
            (should (eq (key-binding (kbd "C-c i")) 'org-insert-link))))
      (define-key global-map (kbd "C-c i") original))))

(ert-deftest emacsvox-agent-shell-explicit-input-upstream-bindings ()
  "Input entry keys are free upstream; conditional RET leaves contextual actions."
  (let ((bindings (emacsvox-agent-shell-test--public-key-bindings
                   emacsvox-agent-shell--input-map t)))
    (dolist (key '("RET" "<return>" "M-<"))
      (should (assoc key bindings))))
  (dolist (map '(agent-shell-mode-map shell-maker-mode-map
                 agent-shell-viewport-view-mode-map agent-shell-viewport-edit-mode-map
                 agent-shell-ui-fragment-map agent-shell-list-edit-mode-map
                 agent-shell-elicitation-map))
    (dolist (key '("C-c i" "C-c e"))
      (should-not (commandp (lookup-key (symbol-value map) (kbd key))))))
  (emacsvox-agent-shell-test--with-explicit-input
    (goto-char (point-max))
    (dolist (key '("RET" "<return>"))
      (should (eq (key-binding (kbd key)) 'emacsvox-agent-shell-edit-input)))
    (let ((inhibit-read-only t))
      (goto-char (point-min))
      (insert-before-markers "Earlier response\n"))
    (goto-char (point-min))
    (should (eq (key-binding (kbd "RET"))
                (let ((emacsvox-agent-shell--input-active nil))
                  (key-binding (kbd "RET")))))
    (dolist (map '(agent-shell-elicitation-map
                   agent-shell-ui-fragment-map))
      (let ((overriding-local-map (symbol-value map)))
        (should (eq (key-binding (kbd "RET"))
                    (let ((emacsvox-agent-shell--input-active nil))
                      (key-binding (kbd "RET")))))))))

(ert-deftest emacsvox-agent-shell-persistent-prompt-keeps-navigation-keys-editable ()
  "Busy live prompts insert navigation letters; transcript keys navigate."
  (dolist (busy '(nil t))
    (dolist (key '("[" "]" "t" "T" "h" "H" "k" "K"
                   "u" "U" "l" "L" "e" "E" "j" "J" "n" "p" "S"))
      (save-window-excursion
        (emacsvox-agent-shell-test--with-current-session
          (switch-to-buffer (current-buffer))
          (use-local-map agent-shell-mode-map)
          (emacsvox-agent-shell--table-navigation-setup)
          (let (selected)
            (cl-letf (((symbol-function 'shell-maker-busy) (lambda () busy))
                      ((symbol-function 'emacsvox-agent-shell--select-and-jump-block)
                       (lambda (&rest _) (setq selected t))))
              (emacsvox-agent-shell-test--capture-events
                (execute-kbd-macro (kbd key)))
              (should (equal (buffer-string) (concat "Test> " key)))
              (should (= (point) (point-max)))
              (should-not selected)
              (goto-char (point-min))
              (emacsvox-agent-shell-test--capture-events
                (execute-kbd-macro (kbd "]")))
              (should selected))))))))

(ert-deftest emacsvox-agent-shell-prompt-vertical-arrows-stay-put ()
  "Idle and busy shell prompts keep their draft and point on table arrows."
  (dolist (busy '(nil t))
    (save-window-excursion
      (emacsvox-agent-shell-test--with-current-session
        (switch-to-buffer (current-buffer))
        (use-local-map agent-shell-mode-map)
        (emacsvox-agent-shell--table-navigation-setup)
        (insert "(draft)")
        (let ((text (buffer-string)))
          (dolist (case '(("C-M-<down>" . 6) ("C-M-<up>" . 7)))
            (goto-char (+ (point-min) (cdr case)))
            (let ((origin (point)))
              (cl-letf (((symbol-function 'shell-maker-busy) (lambda () busy)))
                (emacsvox-agent-shell-test--capture-events
                  (execute-kbd-macro (kbd (car case)))))
              (should (= (point) origin))
              (should (equal (buffer-string) text)))))))))

(ert-deftest emacsvox-agent-shell-upstream-binding-overlap-is-reviewed ()
  "Pin upgrades must not silently introduce additional command overrides."
  (let (overlap)
    (dolist (own '(emacsvox-agent-shell--input-map
                   emacsvox-agent-shell--speech-control-map
                   emacsvox-agent-shell--table-navigation-map
                   emacsvox-agent-shell--block-repeat-map))
      (dolist (upstream
               (append '(agent-shell-mode-map shell-maker-mode-map
                         agent-shell-markdown--blockquote-map
                         agent-shell-viewport-view-mode-map
                         agent-shell-viewport-edit-mode-map
                         agent-shell-ui-fragment-map
                         agent-shell-list-edit-mode-map
                         agent-shell-elicitation-map)
                       (when (boundp 'agent-shell-annotation-mode-map)
                         '(agent-shell-annotation-mode-map))
                       (when (version<= "1.0.6" agent-shell--version)
                         '(agent-shell-markdown--source-block-map
                           agent-shell-markdown--table-cell-map))))
        (dolist (entry (append
                       (emacsvox-agent-shell-test--public-key-bindings
                        (symbol-value own) t)
                       ;; No-op keys also displace upstream commands.
                       (when (eq own 'emacsvox-agent-shell--speech-control-map)
                         '(("C-M-<up>" . ignore) ("C-M-<down>" . ignore)))))
          (let ((key (kbd (car entry))))
            ;; A command on a shorter key also conflicts with a new prefix.
            (dotimes (index (length key))
              (let* ((prefix (seq-take key (1+ index)))
                     (binding (lookup-key (symbol-value upstream) prefix)))
                (when (commandp binding)
                  (cl-pushnew (list own upstream (key-description prefix) binding)
                              overlap :test #'equal))))))))
    (should
     (equal
      (sort overlap (lambda (a b) (string< (prin1-to-string a) (prin1-to-string b))))
      ;; Return activates Explicit input only at the live prompt. Elsewhere
      ;; these upstream actions keep their bindings, including on inline controls.
      `((emacsvox-agent-shell--input-map
         agent-shell-elicitation-map "RET" agent-shell-elicitation-act)
        (emacsvox-agent-shell--input-map
         agent-shell-markdown--blockquote-map "RET" agent-shell-markdown-copy-blockquote-at-point)
        ,@(when (version<= "1.0.6" agent-shell--version)
            '((emacsvox-agent-shell--input-map agent-shell-markdown--source-block-map
               "RET" agent-shell-markdown-copy-source-block-at-point)
              (emacsvox-agent-shell--input-map agent-shell-markdown--table-cell-map
               "RET" agent-shell-markdown-copy-table-cell-at-point)))
        (emacsvox-agent-shell--input-map agent-shell-mode-map "RET" comint-send-input)
        (emacsvox-agent-shell--input-map
         agent-shell-ui-fragment-map "RET" agent-shell-ui-toggle-fragment)
        (emacsvox-agent-shell--input-map shell-maker-mode-map "RET" comint-send-input)
        (emacsvox-agent-shell--speech-control-map
         agent-shell-viewport-view-mode-map "t" agent-shell-viewport-set-session-thought-level)
        (emacsvox-agent-shell--table-navigation-map
         agent-shell-mode-map "r" agent-shell-quote-region)
        (emacsvox-agent-shell--table-navigation-map
         agent-shell-viewport-view-mode-map "a" agent-shell-viewport-reply-again)
        (emacsvox-agent-shell--table-navigation-map
         agent-shell-viewport-view-mode-map "c" agent-shell-viewport-reply-continue)
        (emacsvox-agent-shell--table-navigation-map
         agent-shell-viewport-view-mode-map "q" bury-buffer)
        (emacsvox-agent-shell--table-navigation-map
         agent-shell-viewport-view-mode-map "r" agent-shell-viewport-reply))))))

(ert-deftest emacsvox-agent-shell-viewport-editor-keeps-navigation-letters ()
  "Viewport editing keeps letters literal and native submit routes reachable."
  (dolist (busy '(nil t))
    (save-window-excursion
      (emacsvox-agent-shell-test--with-current-session
        (let ((shell (current-buffer))
              (agent-shell-file-completion-enabled nil)
              (text "[]tThHkKuUlLeEjJnpS"))
          (with-temp-buffer
            (cl-letf (((symbol-function 'agent-shell-viewport--update-header) #'ignore)
                      ((symbol-function 'agent-shell--shell-buffer)
                       (lambda (&rest _) shell))
                      ((symbol-function 'shell-maker-busy) (lambda () busy)))
              (agent-shell-viewport-edit-mode)
              (emacsvox-agent-shell--table-navigation-setup)
              (switch-to-buffer (current-buffer))
              (emacsvox-agent-shell-test--capture-events
                (execute-kbd-macro text))
              (should (equal (buffer-string) text))
              (dolist (key '("C-M-<up>" "C-M-<down>"))
                (let ((origin (point)))
                  (emacsvox-agent-shell-test--capture-events
                    (execute-kbd-macro (kbd key)))
                  (should (= (point) origin))
                  (should (equal (buffer-string) text))))
              (should-not emacsvox-agent-shell--table-navigation-active)
              (should (eq (key-binding (kbd "C-c C-c"))
                          #'agent-shell-viewport-compose-send))
              (should (eq (key-binding (kbd "M-RET"))
                          #'agent-shell-viewport-compose-send-override))
              (should (eq (key-binding (kbd "C-c C-k"))
                          #'agent-shell-viewport-compose-cancel)))))))))

(ert-deftest emacsvox-agent-shell-table-prefix-survives-repeat-navigation ()
  "Entering a table by repeat navigation must leave its copy prefix usable."
  (dolist (mode '(agent-shell-mode agent-shell-viewport-view-mode))
    (save-window-excursion
      (emacsvox-agent-shell-test--with-rendered-table
          "before\n| A | B |\n|---|---|\n| one | two |\nafter\n"
        (switch-to-buffer (current-buffer))
        (setq major-mode mode)
        (use-local-map (if (eq mode 'agent-shell-mode) agent-shell-mode-map
                         agent-shell-viewport-view-mode-map))
        (goto-char (point-min))
        (emacsvox-agent-shell--table-navigation-setup)
        (let ((kill-ring nil) (kill-ring-yank-pointer nil))
          (unwind-protect
              (progn
                (emacsvox-agent-shell-test--capture-events
                  (execute-kbd-macro (kbd "t")))
                (should emacsvox-agent-shell--table-navigation-active)
                (should (eq (key-binding (kbd "k r"))
                            #'emacsvox-agent-shell-table-copy-row))
                (emacsvox-agent-shell-test--capture-events
                  (execute-kbd-macro (kbd "k r")))
                (should (equal (current-kill 0) "A\tB"))
                (emacsvox-agent-shell-test--capture-events
                  (execute-kbd-macro (kbd "M-<down>")))
                (should-not emacsvox-agent-shell--table-navigation-active)
                (should (eq (key-binding (kbd "r"))
                            (if (eq mode 'agent-shell-mode) #'agent-shell-quote-region
                              #'agent-shell-viewport-reply))))
            (emacsvox-agent-shell--table-navigation-cleanup)))))))

(ert-deftest emacsvox-agent-shell-busy-context-keeps-editable-input ()
  "Context insertion must preserve the transcript and literal prompt keys."
  (dolist (command '(agent-shell-quote-region agent-shell-send-region
                     agent-shell-send-dwim))
    (save-window-excursion
      (emacsvox-agent-shell-test--with-current-session
        (switch-to-buffer (current-buffer))
        (use-local-map agent-shell-mode-map)
        (emacsvox-agent-shell--table-navigation-setup)
        (goto-char (point-min))
        (insert-before-markers "Previous answer\n\n")
        (let ((transcript (buffer-substring (point-min)
                                            (agent-shell--prompt-input-start))))
          (set-mark (point-min))
          (goto-char (+ (point-min) (length "Previous answer")))
          (setq mark-active t)
          (setq-local transient-mark-mode t)
          (cl-letf (((symbol-function 'shell-maker-busy) (lambda () t))
                    ((symbol-function 'agent-shell--shell-buffer)
                     (lambda (&rest _) (current-buffer)))
                    ((symbol-function 'agent-shell--get-region-context)
                     (lambda (&rest _) "Selected context"))
                    ((symbol-function 'agent-shell--context)
                     (lambda (&rest _) "Selected context"))
                    ((symbol-function 'agent-shell--display-buffer) #'ignore)
                    ((symbol-function 'agent-shell--prompt-queue-read)
                     (lambda (&rest _) (ert-fail "Live input was queued"))))
            (emacsvox-agent-shell-test--capture-events
              (call-interactively command))
            (should
             (string-match-p
              (if (eq command 'agent-shell-quote-region)
                  "> Previous answer" "Selected context")
              (agent-shell--prompt-input)))
            (goto-char (point-max))
            (deactivate-mark)
            (emacsvox-agent-shell-test--capture-events
              (execute-kbd-macro (kbd "t")))
            (should (eq (char-before) ?t))
            (should-not (map-elt agent-shell--state :pending-prompts))
            (should
             (equal-including-properties
              transcript (buffer-substring (point-min)
                                           (agent-shell--prompt-input-start))))))))))

(ert-deftest emacsvox-agent-shell-image-preview-survives-busy-submission ()
  "Speech advice must preserve image metadata through queueing and steering."
  (dolist (route '(agent-shell-busy-submit-queue agent-shell-busy-submit-steer))
    (emacsvox-agent-shell-test--with-current-session
      (let ((agent-shell-busy-submit-default-function route)
            (image (propertize "@screenshot.png" 'display 'preview
                               'agent-shell-context-image t))
            handed-off)
        (insert "Describe " image)
        (cl-letf (((symbol-function 'shell-maker-busy) (lambda () t))
                  ((symbol-function 'agent-shell-steering-supported-p)
                   (lambda () t))
                  ((symbol-function 'agent-shell-experimental--send-steering)
                   (lambda (&rest args)
                     (setq handed-off (plist-get args :prompt))))
                  ((symbol-function 'agent-shell--prompt-queue-echo) #'ignore))
          (emacsvox-agent-shell-test--capture-events
            (call-interactively #'agent-shell-submit)))
        (should-not (agent-shell--prompt-input))
        (when (eq route 'agent-shell-busy-submit-queue)
          (let ((queued (car (map-elt agent-shell--state :pending-prompts))))
            (should (equal-including-properties queued (concat "Describe " image))))
          (cl-letf (((symbol-function 'shell-maker-busy) #'ignore)
                    ((symbol-function 'shell-maker-submit)
                     (lambda () (setq handed-off (agent-shell--prompt-input)))))
            (emacsvox-agent-shell-test--capture-events
              (agent-shell--prompt-queue-process-next))))
        (should (equal-including-properties handed-off (concat "Describe " image)))))))

(ert-deftest emacsvox-agent-shell-native-image-paste-preserves-draft ()
  "Native clipboard insertion leaves the draft readable without stale yank speech."
  (require 'yank-media)
  (let ((directory (make-temp-file "emacsvox-agent-image-" t)))
    (unwind-protect
        (dolist (busy '(nil t))
          (save-window-excursion
            (emacsvox-agent-shell-test--with-current-session
              (switch-to-buffer (current-buffer))
              (insert "Describe this ")
              (set-mark (point-min))
              (yank-media-handler "image/.*" #'agent-shell--yank-media-image)
              (cl-letf (((symbol-function 'shell-maker-busy) (lambda () busy))
                        ((symbol-function 'agent-shell--shell-buffer)
                         (lambda (&rest _) (current-buffer)))
                        ((symbol-function 'agent-shell--dot-subdir)
                         (lambda (&rest _) directory))
                        ((symbol-function 'agent-shell--display-buffer) #'ignore)
                        ((symbol-function 'yank-media--find-matching-media)
                         (lambda (&rest _) '(image/png)))
                        ((symbol-function 'yank-media--get-selection)
                         (lambda (&rest _) "image bytes")))
                (let ((events (emacsvox-agent-shell-test--capture-events
                                (call-interactively #'yank-media))))
                  (should-not (member '(icon yank-object) events))
                  (should-not (member '(speak "Describe this ") events))))
              (let ((input (agent-shell--prompt-input)))
                (should (string-prefix-p "Describe this" input))
                (should (string-match-p "@.*clipboard-.*\\.png" input))
                (should (string-match-p "clipboard-"
                                        (emacsvox-agent-shell--prepare-speech-text input))))
              (should-not (map-elt agent-shell--state :pending-prompts)))))
      (delete-directory directory t))))

(when (featurep 'agent-shell-annotation)
  (ert-deftest emacsvox-agent-shell-annotation-submit-respects-drafts ()
    "Do not submit an unsent draft or announce a declined stale comment."
    (save-window-excursion
      (emacsvox-agent-shell-test--with-current-session
        (let* ((shell (current-buffer))
               (agent-shell-prefer-viewport-interaction nil)
               sent
               (submit (lambda (&rest _) (setq sent t))))
          (insert "Keep this draft")
          (with-temp-buffer
            (let ((source (current-buffer)))
              (switch-to-buffer source)
              (insert "text")
              (unwind-protect
                  (cl-letf (((symbol-function 'agent-shell--shell-buffer) (lambda (&rest _) shell)))
                    (advice-add 'shell-maker-submit :override submit '((depth . 50)))
                    (emacsvox-agent-shell-test--annotate "Check this")
                    (let ((events (emacsvox-agent-shell-test--capture-events
                                    (call-interactively #'agent-shell-annotation-submit-all))))
                      (should (string-match-p "unsent prompt" (cadr (assq 'message events))))
                      (should-not (assq 'speak events)))
                    (with-current-buffer shell
                      (should-not sent)
                      (should (string-match-p "Keep this draft" (buffer-string)))
                      (should (string-match-p "Check this" (buffer-string)))
                      (delete-region (cdr comint-last-prompt) (point-max)))
                    (switch-to-buffer source)
                    (emacsvox-agent-shell-test--annotate "Check again")
                    (insert "changed")
                    (let ((accept nil))
                      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) accept)))
                        (should-not (assq 'speak (emacsvox-agent-shell-test--capture-events
                                                   (call-interactively #'agent-shell-annotation-submit-all))))
                        (should agent-shell-annotation--items)
                        (setq accept t)
                        (let ((events (emacsvox-agent-shell-test--capture-events
                                        (call-interactively #'agent-shell-annotation-submit-all))))
                          (should (equal (cadr (assq 'speak events)) "1 annotation submitted."))
                          (should sent)))))
                (advice-remove 'shell-maker-submit submit)
                (with-current-buffer source (agent-shell-annotation-mode -1)))))))))

  (ert-deftest emacsvox-agent-shell-annotation-busy-submit-reports-actual-route ()
    "A request to steer may fall back to the queue.  Announce only the outcome."
    (save-window-excursion
      (emacsvox-agent-shell-test--with-current-session
        (setq-local shell-maker--busy t)
        (let ((shell (current-buffer))
              (agent-shell-busy-submit-default-function #'agent-shell-busy-submit-steer)
              request)
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (insert "text")
            (unwind-protect
                (dolist (supported '(nil t))
                  (cl-letf (((symbol-function 'agent-shell--shell-buffer) (lambda (&rest _) shell))
                            ((symbol-function 'agent-shell-steering-supported-p) (lambda () supported))
                            ((symbol-function 'agent-shell--send-request)
                             (lambda (&rest args) (setq request (plist-get args :request)))))
                    (emacsvox-agent-shell-test--annotate "Please check")
                    (let ((events (emacsvox-agent-shell-test--capture-events
                                    (call-interactively #'agent-shell-annotation-submit-all))))
                      (should (equal (seq-filter (lambda (e) (eq (car e) 'speak)) events)
                                     (if supported '((speak "1 annotation sent as steering."))
                                       '((speak "1 annotation queued.")))))
                      (should-not agent-shell-annotation--items)
                      (if supported
                          (should request)
                        (should-not request)
                        (with-current-buffer shell
                          (should (string-match-p "Please check"
                                                  (car (map-elt agent-shell--state :pending-prompts)))))))))
              (agent-shell-annotation-mode -1))))))))

(ert-deftest emacsvox-agent-shell-viewport-submit-reports-actual-busy-route ()
  "Normal, override and custom busy routes report queueing or steering once."
  (dolist (keep-composing '(nil t))
    (dolist (case '((agent-shell-busy-submit-queue t nil queued)
                    (agent-shell-busy-submit-steer t nil steered)
                    (agent-shell-busy-submit-steer nil nil queued)
                    (agent-shell-busy-submit-queue t t steered)
                    (agent-shell-busy-submit-queue nil t queued)
                    (ignore t nil sent)))
      (emacsvox-agent-shell-test--with-current-session
        (let ((shell (current-buffer))
              (agent-shell-session-strategy 'new-deferred)
              (agent-shell-viewport-dismiss-on-send t)
              (agent-shell-busy-submit-default-function (nth 0 case))
              (agent-shell-busy-submit-override-function #'agent-shell-busy-submit-steer)
              (current-prefix-arg keep-composing)
              request presentations)
          (with-temp-buffer
            (setq major-mode 'agent-shell-viewport-edit-mode)
            (insert "Change course")
            (cl-letf (((symbol-function 'agent-shell-viewport--shell-buffer)
                       (lambda (&rest _) shell))
                      ((symbol-function 'emacsvox-agent-shell--session-buffer)
                       (lambda (&rest _) shell))
                      ((symbol-function 'agent-shell-status) (lambda (&rest _) 'busy))
                      ((symbol-function 'agent-shell-viewport--busy-p) (lambda () t))
                      ((symbol-function 'agent-shell-steering-supported-p)
                       (lambda () (nth 1 case)))
                      ((symbol-function 'agent-shell--send-request)
                       (lambda (&rest args) (setq request (plist-get args :request))))
                      ((symbol-function 'agent-shell--prompt-queue-echo) #'ignore)
                      ((symbol-function 'agent-shell-viewport--initialize) #'erase-buffer)
                      ((symbol-function 'agent-shell-viewport--dismiss) #'ignore)
                      ((symbol-function 'emacsvox-agent-shell--submit-text-feedback)
                       (lambda (text facts &rest _) (push (list text facts) presentations))))
              (call-interactively
               (if (nth 2 case) #'agent-shell-viewport-compose-send-override
                 #'agent-shell-viewport-compose-send)))
            (should (string-empty-p (buffer-string))))
          (should (= 1 (length presentations)))
          (should (eq (plist-get (cadar presentations) :agent-prompt-disposition)
                      (nth 3 case)))
          (should (emacsvox-aural-canonical-facts (cadar presentations)))
          (should (equal (caar presentations)
                         (concat
                          (pcase (nth 3 case)
                            ('queued "Prompt queued.")
                            ('steered "Steering sent.")
                            (_ "Prompt sent."))
                          (if keep-composing " Continue composing."
                            " Compose window dismissed."))))
          (should (equal (map-elt agent-shell--state :pending-prompts)
                         (and (eq (nth 3 case) 'queued) '("Change course"))))
          (should (equal (map-elt request :method)
                         (and (eq (nth 3 case) 'steered) "_session/steering"))))))))

(ert-deftest emacsvox-agent-shell-current-codex-output-reaches-full-speech ()
  "Real upstream tool dispatch must preserve rawOutput and changed output."
  (emacsvox-agent-shell-test--with-current-session
    (let ((emacsvox-agent-shell-tool-output-verbosity 'full)
          (agent-shell-tool-use-expand-by-default t)
          spoken)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest args) (push (cons text args) spoken))))
        (dolist (output '("All tests passed" "All tests passed" "One test failed"))
          (agent-shell--on-notification
           :state agent-shell--state
           :acp-notification
           `((method . "session/update")
             (params . ((update . ((sessionUpdate . "tool_call_update")
                                  (toolCallId . "command-1")
                                  (title . "Run tests") (status . "completed")
                                  (rawOutput . ((formatted_output . ,output)))))))))))
      (should (= 2 (length spoken)))
      (should (string-match-p "All tests passed" (car (cadr spoken))))
      (should (string-match-p "One test failed" (caar spoken)))
      (should (memq 'agent-tool-output-updated
                    (plist-get (plist-get (cdar spoken) :facts) :events)))
      (dolist (entry spoken)
        (should (eq 'notification (plist-get (cdr entry) :lane)))))))

(ert-deftest emacsvox-agent-shell-late-tool-status-stays-deduplicated ()
  "Unchanged background tool status stays quiet across successful or failed turns."
  (dolist (lifecycle '(turn-complete error))
    (emacsvox-agent-shell-test--with-current-session
      (let ((emacsvox-agent-shell-tool-output-verbosity 'summary)
            (emacsvox-agent-shell-signal-processing nil)
            spoken)
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest _)
                     (when (string-prefix-p "Tool " text)
                       (push (substring-no-properties text) spoken)))))
          (agent-shell--on-notification
           :state agent-shell--state
           :acp-notification
           '((method . "session/update")
             (params . ((update . ((sessionUpdate . "tool_call")
                                  (toolCallId . "background-1")
                                  (kind . "execute")
                                  (title . "Background task")
                                  (status . "in_progress")))))))
          ;; Replay upstream's retention before its turn-end lifecycle event.
          (map-put! agent-shell--state :tool-calls
                    (agent-shell--unfinished-tool-calls
                     :tool-calls (map-elt agent-shell--state :tool-calls)))
          (agent-shell--emit-event :event lifecycle
                                  :data '((:stop-reason . "end_turn")))
          (dolist (status '("in_progress" "completed" "completed"))
            (agent-shell--on-notification
             :state agent-shell--state
             :acp-notification
             `((method . "session/update")
               (params . ((update . ((sessionUpdate . "tool_call_update")
                                    (toolCallId . "background-1")
                                    (status . ,status)))))))))
        (should (equal (nreverse spoken)
                       '("Tool started: Background task."
                         "Tool completed: Background task.")))
        ;; The following turn can discard the now-finished group.
        (map-put! agent-shell--state :tool-calls
                  (agent-shell--unfinished-tool-calls
                   :tool-calls (map-elt agent-shell--state :tool-calls)))
        (agent-shell--emit-event :event lifecycle
                                :data '((:stop-reason . "end_turn")))
        (should (zerop (hash-table-count emacsvox-agent-shell--tool-call-status-cache)))
        (should-not emacsvox-agent-shell--tool-output-cache)))))

(ert-deftest emacsvox-agent-shell-late-tool-output-keeps-retained-group-history ()
  "Retained siblings suppress duplicate output while changed output still speaks."
  (emacsvox-agent-shell-test--with-current-session
    (let ((emacsvox-agent-shell-tool-output-verbosity 'full)
          (emacsvox-agent-shell-signal-processing nil)
          spoken)
      (cl-labels
          ((update
            (id status &optional output)
            (agent-shell--on-notification
             :state agent-shell--state
             :acp-notification
             `((method . "session/update")
               (params . ((update . ((sessionUpdate . "tool_call_update")
                                    (toolCallId . ,id) (title . ,id)
                                    (status . ,status)
                                    (rawOutput . ((formatted_output . ,output)))))))))))
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest args) (push (cons text args) spoken))))
          (update "finished" "completed" "Original output")
          (update "running" "in_progress")
          (update "discarded" "completed" "Unrelated output")
          (dolist (id '("finished" "running"))
            (agent-shell--save-tool-call agent-shell--state id '((:group-id . "kept"))))
          (agent-shell--save-tool-call agent-shell--state "discarded" '((:group-id . "done")))
          (map-put! agent-shell--state :tool-calls
                    (agent-shell--unfinished-tool-calls
                     :tool-calls (map-elt agent-shell--state :tool-calls)))
          (agent-shell--emit-event :event 'turn-complete
                                  :data '((:stop-reason . "end_turn")))
          (should (= 2 (hash-table-count emacsvox-agent-shell--tool-call-status-cache)))
          (should (= 1 (hash-table-count emacsvox-agent-shell--tool-output-cache)))
          (setq spoken nil)
          (update "finished" "completed" "Original output")
          (should-not spoken)
          (update "finished" "completed" "Updated output")
          (should (= 1 (length spoken)))
          (should (string-match-p "Updated output" (caar spoken)))
          (should (memq 'agent-tool-output-updated
                        (plist-get (plist-get (cdar spoken) :facts) :events))))))))

(ert-deftest emacsvox-agent-shell-long-tool-output-announces-upstream-omission ()
  "Full speech retains upstream truncation notices and following output lines."
  (dolist (expanded '(nil t))
    (emacsvox-agent-shell-test--with-current-session
      (let ((emacsvox-agent-shell-tool-output-verbosity 'full)
            (agent-shell-tool-use-expand-by-default expanded)
            spoken)
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest _) (push text spoken))))
          (agent-shell--on-notification
           :state agent-shell--state
           :acp-notification
           `((method . "session/update")
             (params (update
                      (sessionUpdate . "tool_call_update")
                      (toolCallId . "long-output") (title . "Read output")
                      (status . "completed")
                      (content . [((type . "content")
                                   (content (type . "text")
                                            (text . ,(concat (make-string 33000 ?x)
                                                             "\nlast line"))))]))))))
        (should (= 1 (length spoken)))
        (should (string-match-p "32600 characters omitted" (car spoken)))
        (should (string-match-p "last line" (car spoken)))
        (should-not (string-match-p "automatic speech shortened" (car spoken)))))))

(ert-deftest emacsvox-agent-shell-fenced-tool-output-survives-rendering ()
  "Standard ACP output, including Pi terminal text, must retain its last line."
  (dolist (expanded '(nil t))
    (emacsvox-agent-shell-test--with-current-session
      (let ((emacsvox-agent-shell-tool-output-verbosity 'full)
            (agent-shell-tool-use-expand-by-default expanded)
            spoken)
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest _) (push text spoken))))
          (agent-shell--on-notification
           :state agent-shell--state
           :acp-notification
           '((method . "session/update")
             (params (update
                      (sessionUpdate . "tool_call_update")
                      (toolCallId . "terminal-1") (title . "Run tests")
                      (status . "completed")
                      (content . [((type . "content")
                                   (content (type . "text")
                                            (text . "```\nhello\nworld\n```")))]))))))
        (should (= (length spoken) 1))
        (should (string-match-p "hello\nworld" (car spoken)))
        (should-not (string-match-p "⧉" (car spoken)))))))

(ert-deftest emacsvox-agent-shell-tool-output-capture-stops-at-next-fragment ()
  "Refresh stale Markdown bounds without reading the next fragment's body."
  (with-temp-buffer
    (let ((emacsvox-agent-shell--rendering-tool-update
           (list :buffer (current-buffer) :event t :qualified-id "0-tool")))
      (insert (propertize "complete output" 'agent-shell-ui-section 'body
                          'agent-shell-ui-state '(:qualified-id "0-tool"))
              (propertize "neighbour" 'agent-shell-ui-section 'body
                          'agent-shell-ui-state '(:qualified-id "0-other")))
      (emacsvox-agent-shell--record-tool-output-section
       '((:body . ((:start . 1) (:end . 4)))))
      (should (equal (plist-get emacsvox-agent-shell--rendering-tool-update :output)
                     "complete output")))))

(ert-deftest emacsvox-agent-shell-steering-confirms-actual-outcomes ()
  "Run upstream steering callbacks and confirm each outcome exactly once."
  (dolist (outcome '("injected" "failed" "startedNewTurn" "promptRequired"))
    (emacsvox-agent-shell-test--with-current-session
      (let (callback interrupted submissions)
        (cl-letf (((symbol-function 'acp-send-request)
                   (lambda (&rest args) (setq callback (plist-get args :on-success))))
                  ((symbol-function 'agent-shell--prompt-content-blocks) (lambda (_) []))
                  ((symbol-function 'agent-shell-interrupt) (lambda (&rest _) (setq interrupted t)))
                  ((symbol-function 'agent-shell--insert-to-shell-buffer)
                   (lambda (&rest _) (setq-local shell-maker--busy t)))
                  ;; Upstream rendering can emit action-only feedback through
                  ;; the core advice loaded by the complete unit suite.
                  ((symbol-function 'emacsvox-aural-submit-actions) #'ignore)
                  ((symbol-function 'tts-speak) #'ignore)
                  ((symbol-function 'tts-notify) #'ignore)
                  ((symbol-function 'emacsvox-icon) #'ignore)
                  ((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest args) (push (cons text args) submissions))))
          (agent-shell-experimental--send-steering :state agent-shell--state :prompt "Change course")
          (should-not submissions)
          (funcall callback (list (cons 'outcome outcome))))
        (should (= 1 (length submissions)))
        (should (eq (plist-get (cdar submissions) :lane) 'notification))
        (should (eq (plist-get (plist-get (cdar submissions) :facts) :agent-steering-result)
                    (pcase outcome ("injected" 'accepted) ("failed" 'declined)
                           ("startedNewTurn" 'detached) (_ 'submitted))))
        (should (eq (and interrupted t) (equal outcome "failed")))))))

(ert-deftest emacsvox-agent-shell-steering-failure-and-disabled-callback ()
  "Transport failure speaks its reason; callbacks after disable stay silent."
  (dolist (disabled '(nil t))
    (emacsvox-agent-shell-test--with-current-session
      (let (callback submissions original-ran)
        (cl-letf (((symbol-function 'acp-send-request)
                   (lambda (&rest args) (setq callback (plist-get args :on-failure))))
                  ((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest _) (push text submissions))))
          (agent-shell--send-request
           :state agent-shell--state :buffer (current-buffer)
           :request '((:method . "_session/steering"))
           :on-failure (lambda (&rest _) (setq original-ran t)))
          (when disabled (emacsvox-agent-shell--buffer-cleanup))
          (funcall callback '((message . "Not supported")) nil))
        (should original-ran)
        (if disabled (should-not submissions)
          (should (string-match-p "Not supported" (car submissions))))))))

(ert-deftest emacsvox-agent-shell-push-completes-before-next-queued-turn ()
  "Accepted pushes speak their rendered answer exactly once, before queue drain."
  (emacsvox-agent-shell-test--with-current-session
    (let (answer-at-drain)
      (let ((events
             (emacsvox-agent-shell-test--capture-events
               (cl-letf (((symbol-function 'acp-send-response) #'ignore))
                 (agent-shell-experimental--on-session-push-request
                  :state agent-shell--state
                  :acp-request '((method . "session/push") (id . 42)))
                 (should emacsvox-agent-shell--response-turn-active-p)
                 (agent-shell--on-notification
                  :state agent-shell--state
                  :acp-notification
                  '((method . "session/update")
                    (params . ((update . ((sessionUpdate . "agent_message_chunk")
                                         (content . ((type . "text") (text . "Pushed answer")))))))))
                 (agent-shell-experimental--on-session-push-end
                  :state agent-shell--state
                  :on-finished
                  (lambda ()
                    (setq answer-at-drain emacsvox-agent-shell--last-completed-answer)
                    (emacsvox-agent-shell--begin-response-turn)))
                 (agent-shell-experimental--on-session-push-end
                  :state agent-shell--state :on-finished #'ignore)))))
        (should (= 1 (cl-count '(speak "Pushed answer") events :test #'equal)))
        (should (equal "Pushed answer" (substring-no-properties answer-at-drain)))
        (should-not emacsvox-agent-shell--push-active-p)))))

(ert-deftest emacsvox-agent-shell-rejected-push-preserves-running-response ()
  "A rejected push must not reset a user turn's collected response."
  (emacsvox-agent-shell-test--with-current-session
    (setf (alist-get :active-requests agent-shell--state)
          '(((:method . "session/prompt"))))
    (emacsvox-agent-shell--begin-response-turn)
    (emacsvox-agent-shell-test--render-response-section
     :namespace-id "0" :block-id "1-agent_message_chunk" :body "Existing answer")
    (let ((ids emacsvox-agent-shell--pending-speech-qualified-ids))
      (should-not
       (emacsvox-agent-shell-test--capture-events
         (cl-letf (((symbol-function 'acp-send-response) #'ignore))
           (agent-shell-experimental--on-session-push-request
            :state agent-shell--state
            :acp-request '((method . "session/push") (id . 42))))))
      (should (equal ids emacsvox-agent-shell--pending-speech-qualified-ids))
      (should-not emacsvox-agent-shell--push-active-p))))

(ert-deftest emacsvox-agent-shell-current-list-editor-speaks-structure ()
  "Actual interactive list commands announce changed structure and no-ops stay quiet."
  (dolist (case '(("- task" "RET" "Bullet, indentation 0." "- task\n- ")
                  ("2. task" "RET" "Item 3, indentation 0." "2. task\n3. ")
                  ("- " "RET" "List ended." "\n")
                  ("- task" "TAB" "Bullet, indentation 2." "  - task")
                  ("  - task" "<backtab>" "Bullet, indentation 0." "- task")
                  ("- task" "<backtab>" nil "- task")))
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert (nth 0 case))
      (agent-shell-list-edit-mode 1)
      (let ((events (emacsvox-agent-shell-test--capture-events
                      (execute-kbd-macro (kbd (nth 1 case))))))
        (should (equal (buffer-string) (nth 3 case)))
        (should (equal (assq-delete-all 'message events)
                       (when (nth 2 case) (list (list 'speak (nth 2 case))))))))))

(ert-deftest emacsvox-agent-shell-queue-announces-start-and-pause ()
  "Queue feedback reflects actual single or merged submissions and paused work."
  (dolist (merge '(nil t))
    (emacsvox-agent-shell-test--with-current-session
      (setq-local emacsvox-agent-shell-speech-level 'notify)
      (setf (alist-get :pending-prompts agent-shell--state) '("first" "second"))
      (let* ((agent-shell-prompt-queue-merge merge)
             (submitted nil)
             (events
              (emacsvox-agent-shell-test--capture-events
                (cl-letf (((symbol-function 'agent-shell--insert-to-shell-buffer)
                           (lambda (&rest args)
                             (setq submitted (plist-get args :text))
                             (agent-shell--emit-event :event 'input-submitted))))
                  (agent-shell--prompt-queue-process-next))
                (agent-shell--prompt-queue-display))))
        (should (equal submitted (if merge "first\n\nsecond" "first")))
        (should (member (list 'notify (if merge
                                        "2 queued prompts started together. 0 remaining."
                                      "Queued prompt started. 1 remaining.")) events))
        (should (eq (not merge)
                    (not (null (seq-some
                                (lambda (event)
                                  (and (eq (car event) 'notify)
                                       (string-prefix-p "Queue paused. 1 prompt waiting."
                                                        (cadr event))))
                                events)))))))))

(ert-deftest emacsvox-agent-shell-grouped-setting-confirms-selected-group ()
  "Confirmed settings use the same unambiguous label as upstream completion."
  (emacsvox-agent-shell-test--with-current-session
    (let* ((option (copy-tree
                    '((:id . "model") (:name . "Model") (:current-value . "a/shared")
                      (:options . (((:value . "a/shared") (:name . "Shared") (:group . "A"))
                                   ((:value . "b/shared") (:name . "Shared") (:group . "B")))))))
           (expected "Model: Shared (B)."))
      (emacsvox-agent-shell--observe-config-options (list option) nil)
      (setf (alist-get :current-value option) "b/shared")
      (let ((events
             (emacsvox-agent-shell-test--capture-events
               (agent-shell--emit-event :event 'config-option-update
                                       :data (list (cons :config-options (list option)))))))
        (should (equal (seq-filter (lambda (event) (eq (car event) 'notify)) events)
                       (list (list 'notify expected))))))))

(ert-deftest emacsvox-agent-shell-config-events-compare-confirmed-values ()
  "Initial config is silent; changed settings announce once across callback/event order."
  (emacsvox-agent-shell-test--with-current-session
    (setf (alist-get :config-options (alist-get :session agent-shell--state))
          '(((:id . "effort") (:name . "Thought level") (:type . "select")
             (:category . "thought_level") (:current-value . "low")
             (:options . (((:value . "low") (:name . "Low"))
                          ((:value . "high") (:name . "High")))))))
    (emacsvox-agent-shell--observe-config-options (emacsvox-agent-shell--config-options) nil)
    (let (callback submissions)
      (cl-letf (((symbol-function 'acp-send-request)
                 (lambda (&rest args) (setq callback (plist-get args :on-success))))
                ((symbol-function 'agent-shell--update-header-and-mode-line) #'ignore)
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest args) (push (cons text args) submissions))))
        (agent-shell-set-config-option-value :id "effort" :value "high")
        (should-not submissions)
        (funcall callback nil)
        (agent-shell--emit-event :event 'config-option-update
                                :data (list (cons :config-options (emacsvox-agent-shell--config-options)))))
      (should (= 1 (length submissions)))
      (should (equal "Thought level: High." (caar submissions)))
      (should (equal "effort" (plist-get (plist-get (cdar submissions) :facts) :agent-setting-id))))))

(ert-deftest emacsvox-agent-shell-permission-operation-updates-are-deduplicated ()
  "Only updates to a pending permission's operation produce a new warning."
  (emacsvox-agent-shell-test--with-current-session
    (let ((request '((:event . permission-request)
                     (:data . ((:request-id . 42) (:tool-call-id . "tool")
                               (:tool-call . ((:title . "Run command")))))))
          (update '((:event . tool-call-update)
                    (:data . ((:tool-call-id . "tool")
                              (:tool-call . ((:title . "Run command") (:status . "pending")
                                             (:command . "echo hello"))))))))
      (emacsvox-agent-shell-test--capture-events
        (agent-shell--emit-event :event 'permission-request :data (map-elt request :data)))
      (let ((events (emacsvox-agent-shell-test--capture-events
                      (dotimes (_ 2)
                        (agent-shell--emit-event :event 'tool-call-update :data (map-elt update :data))))))
        (should (= 1 (cl-count-if (lambda (e) (and (eq (car e) 'notify)
                                                   (string-prefix-p "Permission details changed." (cadr e))))
                                  events)))
        (should (seq-some (lambda (e) (and (eq (car e) 'notify)
                                          (string-match-p "echo hello" (cadr e)))) events)))
      (emacsvox-agent-shell-test--capture-events
        (agent-shell--emit-event :event 'permission-response :data '((:request-id . 42))))
      (should (= 0 (hash-table-count emacsvox-agent-shell--permission-detail-cache))))))

(ert-deftest emacsvox-agent-shell-diff-entry-announces-files-and-hunks ()
  "Open a real upstream diff and announce its structure without accepting it."
  (save-window-excursion
    (let (buffer)
      (unwind-protect
          (let ((events
                 (emacsvox-agent-shell-test--capture-events
                   (setq buffer
                         (agent-shell-diff
                          :diffs '(((:file . "example.txt") (:old . "old\n") (:new . "new\n"))))))))
            (should (buffer-live-p buffer))
            (should (seq-some (lambda (event)
                                (and (eq (car event) 'speak)
                                     (string-match-p "example.txt. 1 file, 1 hunk" (cadr event))))
                              events)))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest emacsvox-agent-shell-new-events-accept-user-speech-and-cues ()
  "Steering facts support a user label and earcon through the real Aural compiler."
  (let* ((emacsvox-aural-active-scheme 'default)
         (emacsvox-aural-enabled-feature-fragments nil)
         (emacsvox-aural-session-rules nil)
         (emacsvox-aural-buffer-rules nil)
         (emacsvox-aural-user-rules
          '((:id test-steering-label
             :match (:role agent-session :module agent-shell
                     :event agent-steering-resolved :agent-steering-result accepted)
             :render (:before (:append ((:id test-label :kind speech :text "Changed course")
                                        (:id test-cue :kind cue :cue select-object)))))))
         (facts '(:role agent-session :events (agent-steering-resolved)
                  :agent-steering-result accepted))
         (context '(:module agent-shell :mode agent-shell-mode :occasion notification))
         (concrete (emacsvox-aural-compile-plan
                    (emacsvox-aural-resolve-active facts context) facts context))
         (actions (emacsvox-aural-concrete-plan-before concrete)))
    (should (= 2 (length actions)))
    (should (equal "Changed course" (emacsvox-aural-concrete-action-text (car actions))))
    (should (eq 'select-object (emacsvox-aural-concrete-action-cue (cadr actions))))))

(ert-deftest emacsvox-agent-shell-new-notifications-identify-background-session ()
  "A background event names its shell and uses the independent notification lane."
  (emacsvox-agent-shell-test--with-current-session
    (rename-buffer "Agent @ notification-test" t)
    (let (submission)
      (cl-letf (((symbol-function 'emacsvox-agent-shell--session-focused-p) (lambda (&optional _) nil))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest arguments) (setq submission (cons text arguments)))))
        (emacsvox-agent-shell--steering-feedback "injected"))
      (should (string-prefix-p "Agent @ notification-test. Steering accepted." (car submission)))
      (should (eq 'notification (plist-get (cdr submission) :lane))))))

(ert-deftest emacsvox-agent-shell-push-error-clears-origin ()
  "An interrupted pushed turn cannot label the next user response as pushed."
  (emacsvox-agent-shell-test--with-current-session
    (setq emacsvox-agent-shell--push-active-p t)
    (emacsvox-agent-shell--begin-response-turn)
    (emacsvox-agent-shell-test--capture-events
      (emacsvox-agent-shell--handle-lifecycle-event
       '((:event . error) (:data . ((:message . "Cancelled"))))))
    (should-not emacsvox-agent-shell--push-active-p)
    (should-not emacsvox-agent-shell--response-turn-active-p)))

(ert-deftest emacsvox-agent-shell-list-editor-delegates-ordinary-feedback ()
  "Non-list TAB and RET preserve native editing advice's interactive ownership."
  (require 'emacsvox-advice)
  (let ((ordinary-events
         (with-temp-buffer
           (setq-local indent-line-function (lambda () (indent-line-to 2)))
           (list
            (emacsvox-agent-shell-test--capture-events
              (funcall-interactively 'indent-for-tab-command))
            (emacsvox-agent-shell-test--capture-events
              (funcall-interactively 'newline))))))
    ;; Observe the native feedback itself: ems-interactive-p consumes ownership,
    ;; so a second test advice cannot independently claim the same command.
    (should (car ordinary-events))
    (with-temp-buffer
      (agent-shell-list-edit-mode 1)
      (setq-local indent-line-function (lambda () (indent-line-to 2)))
      (should
       (equal (emacsvox-agent-shell-test--capture-events
                (funcall-interactively 'agent-shell-list-edit-indent-line))
              (car ordinary-events)))
      (should (= (current-column) 2))
      (should
       (equal (emacsvox-agent-shell-test--capture-events
                (funcall-interactively (key-binding (kbd "RET"))))
              (cadr ordinary-events)))
      (should (equal (buffer-string) "  \n")))))


(ert-deftest emacsvox-agent-shell-table-entry-has-one-navigation-submission ()
  "Entry replaces foreground speech through Aural without a second direct stop."
  (emacsvox-agent-shell-test--with-rendered-table
      "before\n| Name | Role |\n|---|---|\n| Alice | Engineer |\n"
    (goto-char (point-min))
    (emacsvox-agent-shell--table-navigation-setup)
    (search-forward "Engineer")
    (cl-letf (((symbol-function 'tts-stop)
               (lambda (&rest _) (ert-fail "Direct stop bypassed Aural policy"))))
      (let ((presentations
             (emacsvox-agent-shell-test--capture-presentations
               (emacsvox-agent-shell--table-navigation-post-command))))
        (should (= (length presentations) 1))
        (should (eq (nth 4 (car presentations)) 'navigation))))))

(ert-deftest emacsvox-agent-shell-table-adapter-rejects-stale-mapping ()
  "Incomplete rendering drops table keys and refuses stale copies or motion."
  (emacsvox-agent-shell-test--with-rendered-table
      "| Name | Role |\n|---|---|\n| Alice | Engineer |\nAfter\n"
    (goto-char (point-min))
    (search-forward "Engineer")
    (emacsvox-agent-shell--table-navigation-setup)
    (should emacsvox-agent-shell--table-navigation-active)
    (save-excursion
      (goto-char (point-max))
      (insert "Unrelated response update.\n"))
    (should emacsvox-agent-shell--table-navigation-active)
    (let* ((cell (emacsvox-agent-shell--table-snapshot))
           (start (car (plist-get cell :positions)))
           (kill-ring '("previous copy")))
      ;; Simulate a renderer between removal and replacement of cell markers.
      (remove-text-properties start (1+ start)
                              '(agent-shell-markdown-table-cell-start nil))
      (should-not emacsvox-agent-shell--table-navigation-active)
      (emacsvox-agent-shell--table-navigation-post-command)
      (should-not emacsvox-agent-shell--table-navigation-active)
      (let ((origin (point)))
        (should-error (emacsvox-agent-shell-table-next-row) :type 'user-error)
        (should-error (emacsvox-agent-shell-table-copy-cell) :type 'user-error)
        (should (= origin (point)))
        (should (equal kill-ring '("previous copy"))))
      (emacsvox-agent-shell--table-navigation-cleanup)
      (should-not (memq #'emacsvox-agent-shell--table-navigation-invalidate
                        after-change-functions)))))

(ert-deftest emacsvox-agent-shell-table-adapter-preserves-input ()
  "Even rendered table properties in editable drafts cannot claim table keys."
  (dolist (kind '(shell viewport))
    (with-temp-buffer
      (let ((table
             (emacsvox-agent-shell-test--with-rendered-table
                 "| Name | Role |\n|---|---|\n| Alice | Engineer |\n"
               (buffer-string))))
        (if (eq kind 'shell)
            (emacsvox-agent-shell-test--insert-live-chat-input table)
          (setq major-mode 'agent-shell-viewport-edit-mode)
          (insert table)))
      (goto-char (point-min))
      (search-forward "Engineer")
      (let ((original (buffer-string)) (origin (point)))
        (should-not (emacsvox-agent-shell--table-snapshot))
        (emacsvox-agent-shell--table-navigation-setup)
        (emacsvox-agent-shell--table-navigation-post-command)
        (should-not emacsvox-agent-shell--table-navigation-active)
        (should-error (emacsvox-agent-shell-table-copy-cell) :type 'user-error)
        (should (= origin (point)))
        (should (equal original (buffer-string)))))))

(defun emacsvox-agent-shell-test--table-render-refresh ()
  "Check fresh cell mapping after graphical resize and fragment updates."
  (save-window-excursion
    (with-temp-buffer
      (set-window-buffer (selected-window) (current-buffer))
      (setq major-mode 'agent-shell-mode)
      (use-local-map agent-shell-mode-map)
      (setq-local agent-shell-section-functions nil)
      (let ((source "| Name | Notes |\n|---|---|\n| Alice | First |\n")
            (long (concat (apply #'concat (make-list 40 "long content ")) "FINAL"))
            (kill-ring nil) (kill-ring-yank-pointer nil))
        (emacsvox-agent-shell-test--render-response-section
         :namespace-id "tables" :block-id "answer" :body source)
        (goto-char (point-min))
        (search-forward "First")
        (emacsvox-agent-shell--table-navigation-setup)
        (should emacsvox-agent-shell--table-navigation-active)
        (split-window-right 50)
        ;; The same fragment is re-rendered at the narrower width, as during
        ;; response streaming.  The old mapping must not survive replacement.
        (emacsvox-agent-shell-test--render-response-section
         :namespace-id "tables" :block-id "answer"
         :body (concat source "| Bob | " long " |\n"))
        (redisplay t)
        (should-not emacsvox-agent-shell--table-navigation-active)
        (goto-char (point-min))
        (search-forward "First")
        (emacsvox-agent-shell-test--capture-presentations
          (emacsvox-agent-shell--table-navigation-post-command)
          (should emacsvox-agent-shell--table-navigation-active)
          (call-interactively (key-binding (kbd "C-M-<down>")))
          (should (equal (plist-get (emacsvox-agent-shell--table-snapshot) :data) long))
          (call-interactively (key-binding (kbd "w")))
          (should (equal (car kill-ring) long)))
        (let* ((cell (emacsvox-agent-shell--table-snapshot))
               (region (plist-get cell :region)))
          (should (> (count-screen-lines (point) (cdr region)) 1)))
        ;; A deliberate quit survives a real fragment replacement and redisplay.
        (emacsvox-agent-shell-test--capture-presentations
          (call-interactively (key-binding "q")))
        (emacsvox-agent-shell-test--render-response-section
         :namespace-id "tables" :block-id "answer" :body source)
        (delete-other-windows)
        (redisplay t)
        (goto-char (point-min))
        (search-forward "First")
        (emacsvox-agent-shell--table-navigation-post-command)
        (should emacsvox-agent-shell--table-quit-tick)
        (should-not emacsvox-agent-shell--table-navigation-active)
        (emacsvox-agent-shell-test--capture-presentations
          (emacsvox-table-reader-mode 1))
        (should emacsvox-agent-shell--table-navigation-active)
        ;; Replacement by prose ends the contextual map before any next key.
        (emacsvox-agent-shell-test--render-response-section
         :namespace-id "tables" :block-id "answer" :body "Finished response.")
        (should-not emacsvox-agent-shell--table-navigation-active)
        (goto-char (point-min))
        (emacsvox-agent-shell--table-navigation-post-command)
        (should-not (emacsvox-agent-shell--table-snapshot))
        (should-not (eq (key-binding "r") 'emacsvox-agent-shell-table-speak-row))
        (emacsvox-agent-shell--table-navigation-cleanup)))))

(ert-deftest emacsvox-agent-shell-table-graphical-wrapped-navigation ()
  "A real rendered and wrapped table retains full source values and row keys."
  (skip-unless (display-graphic-p))
  (emacsvox-agent-shell-test--wrapped-cell-motion)
  (emacsvox-agent-shell-test--table-render-refresh)
  (save-window-excursion
    (with-temp-buffer
      (set-window-buffer (selected-window) (current-buffer))
      (setq major-mode 'agent-shell-mode)
      (use-local-map agent-shell-mode-map)
      (let ((long (concat (apply #'concat (make-list 80 "long content ")) "FINAL"))
            (emacsvox-agent-shell-table-titles '(column))
            (emacsvox-agent-shell-table-data-position 'first)
            (kill-ring nil) (kill-ring-yank-pointer nil))
        (insert (concat "before\n| Name | Notes |\n|---|---|\n| Alice | " long
                        " |\n| Bob | End |\nafter\n"))
        (agent-shell-markdown-replace-markup)
        (goto-char (point-min))
        (search-forward "Name")
        (emacsvox-agent-shell--table-navigation-setup)
        (emacsvox-agent-shell-test--capture-presentations
          (call-interactively (key-binding (kbd "C-M-<right>")))
          (let ((presentations
                 (emacsvox-agent-shell-test--capture-presentations
                   (call-interactively (key-binding (kbd "C-M-<down>"))))))
            (should (= (length presentations) 1))
            (should (equal (nth 1 (car presentations)) (concat long ", Notes."))))
          (redisplay t)
          (let* ((cell (emacsvox-agent-shell--markdown-table-cell-at-point))
                 (next (emacsvox-table-reader--destination cell 1 0)))
            ;; The renderer may use physical continuation rows or display wraps.
            ;; In either case there must be multiple actual screen lines.
            (should (> (count-screen-lines (point) (cadr next)) 1)))
          ;; Ordinary line commands visit rendered continuation lines without
          ;; retaining the table column; arrows skip to other logical rows.
          (save-excursion
            (let ((origin (point)) (last-command nil)
                  (goal-column nil) (temporary-goal-column nil))
              (should (eq (key-binding (kbd "C-n")) 'next-line))
              (should (eq (key-binding (kbd "C-p")) 'previous-line))
              (funcall-interactively (key-binding (kbd "C-n")) 1)
              (should (> (point) origin))
              (should (= (plist-get
                          (emacsvox-agent-shell--markdown-table-cell-at-point)
                          :row-index)
                         1))
              (let ((continuation (point)))
                (funcall-interactively (key-binding (kbd "C-p")) 1)
                (should (< (point) continuation)))))
          (call-interactively (key-binding (kbd "w")))
          (should (equal (car kill-ring) long))
          (call-interactively (key-binding (kbd "<down>")))
          (should (looking-at "End"))
          (let ((presentations
                 (emacsvox-agent-shell-test--capture-presentations
                   (call-interactively (key-binding (kbd "C-M-<up>"))))))
            (should (= (length presentations) 1))
            (should (equal (nth 1 (car presentations)) (concat long ", Notes."))))
          (call-interactively (key-binding (kbd "C-M-<down>")))
          (should (looking-at "End"))
          (let ((origin (point)))
            (call-interactively (key-binding (kbd "C-M-<down>")))
            (should (= (point) origin))
            (should emacsvox-agent-shell--table-navigation-active))
          (call-interactively (key-binding (kbd "<down>")))
          (should (looking-at "after")))))))


(defun emacsvox-agent-shell-test--question-request ()
  "Return an ACP question covering choices, previews and editable values."
  (json-parse-string
   "{
  \"id\": 123,
  \"method\": \"elicitation/create\",
  \"params\": {
    \"mode\": \"form\",
    \"sessionId\": \"test-session\",
    \"message\": \"Choose a destination\",
    \"requestedSchema\": {
      \"type\": \"object\",
      \"properties\": {
        \"destination\": {
          \"type\": \"string\",
          \"title\": \"Destination\",
          \"default\": \"remote\",
          \"oneOf\": [
            {
              \"const\": \"local\",
              \"title\": \"Local\",
              \"_meta\": {
                \"_claude/askUserQuestionOption\": {
                  \"preview\": \"Keep files on this machine.\"
                }
              }
            },
            {
              \"const\": \"remote\",
              \"title\": \"Remote\"
            }
          ]
        },
        \"backup\": {
          \"type\": \"boolean\",
          \"title\": \"Backup\"
        },
        \"note\": {
          \"type\": \"string\",
          \"title\": \"Note\"
        }
      },
      \"required\": [
        \"destination\"
      ]
    }
  }
}"
   :object-type 'alist :array-type 'array :false-object nil :null-object nil))

(defmacro emacsvox-agent-shell-test--with-question (&rest body)
  "Run BODY with a real question renderer and no agent connection."
  (declare (indent 0) (debug t))
  `(save-window-excursion
     (emacsvox-agent-shell-test--with-current-session
       (switch-to-buffer (current-buffer))
       (use-local-map agent-shell-mode-map)
       (let ((agent-shell-elicitation--experimental-feature-enabled t)
             (agent-shell-persistent-prompt-enabled nil)
             (agent-shell-ui-debug-enabled nil))
         (cl-letf (((symbol-function 'agent-shell--start-idle-timer) #'ignore)
                   ((symbol-function 'acp-send-response) #'ignore))
           ,@body)))))

(defun emacsvox-agent-shell-test--request-permission (id title input &optional choice)
  "Render a permission with ID, TITLE, structured INPUT and approval CHOICE."
  (let ((agent-shell-permission-responder-function nil))
    (agent-shell--on-request
     :state agent-shell--state
     :acp-request
     `((id . ,id) (method . "session/request_permission")
       (params (sessionId . "test-session")
               (toolCall (toolCallId . ,(format "call-%d" id)) (title . ,title)
                         (status . "pending") (kind . "execute") (rawInput . ,input))
               (options . [((optionId . "allow") (kind . "allow_once") (name . ,(or choice "Allow")))
                           ((optionId . "reject") (kind . "reject_once") (name . "Reject"))]))))))

(defun emacsvox-agent-shell-test--question-goto (action &optional key value)
  "Find a rendered question ACTION, optionally matching KEY and VALUE."
  (goto-char (point-min))
  (let (found)
    (while (and (not found) (< (point) (point-max)))
      (let ((control (get-text-property (point) 'agent-shell-elicitation-control)))
        (if (and (eq action (map-elt control :action))
                 (or (not key) (equal key (map-elt control :key)))
                 (or (not value) (equal value (map-elt control :value))))
            (setq found t)
          (goto-char (next-single-property-change
                      (point) 'agent-shell-elicitation-control nil (point-max))))))
    (should found)))

(defun emacsvox-agent-shell-test--question-speech (events)
  "Return only spoken strings from captured EVENTS."
  (mapcar (lambda (event) (substring-no-properties (cadr event)))
          (seq-filter (lambda (event) (memq (car event) '(speak notify))) events)))

(defun emacsvox-agent-shell-test--marked-event-text ()
  "Supply marked text for a synthetic notification."
  (concat "Apple " (propertize "Pears" 'secret t) " "
          (propertize "Muted" 'personality 'inaudible) " "
          (propertize "Mask" 'emacsvox-aural--password-source 'concealed) " "
          (propertize "Fern" 'invisible t) " Lime"))

(ert-deftest emacsvox-agent-shell-event-fields-keep-speech-marks ()
  "Keep marks on errors, setting warnings, tool descriptions and results."
  (require 'emacsvox-test-speech)
  (dolist (kind '(error warning tool-title tool-content tool-output))
    (emacsvox-agent-shell-test--with-question
      (let ((voice-lock-mode t)
            (emacsvox-agent-shell-signal-processing t)
            (emacsvox-agent-shell-speak-tool-calls t)
            (emacsvox-agent-shell-tool-output-verbosity 'full)
            (words (emacsvox-agent-shell-test--marked-event-text)))
        (emacsvox-agent-shell-test--check-response-marks
         (lambda ()
           (interactive)
           (let ((tts-notify-process tts-speaker-process))
             (pcase kind
               ('error (agent-shell--emit-event :event 'error
                                                :data (list (cons :message words))))
               ('warning
                (emacsvox-agent-shell-test--render-response-section
                 :namespace-id "bootstrapping" :block-id "set-model-unapplied"
                 :body (concat "│ Warning: " words " │\n")))
               (_
                (let ((event (emacsvox-agent-shell-test--tool-call-event
                              "results" "completed" (if (eq kind 'tool-title) words "Read")
                              (when (eq kind 'tool-content)
                                (vector (list (list 'content (cons 'text words)))))
                              nil (and (eq kind 'tool-output) words))))
                  (agent-shell--emit-event :event 'tool-call-update
                                           :data (map-elt event :data))))))))))))

(ert-deftest emacsvox-agent-shell-permission-marks-on-duplicate-commands ()
  "Protect the operation whether the title, raw input or both carry marks."
  (require 'emacsvox-test-speech)
  (dolist (source '(title command both))
    (emacsvox-agent-shell-test--with-question
      (let* ((words (emacsvox-agent-shell-test--marked-event-text))
             (plain (substring-no-properties words))
             (title (concat "Run " (if (eq source 'command) plain words)))
             (input (list (cons 'command (if (eq source 'title) plain words))))
             (voice-lock-mode t)
             (emacsvox-agent-shell-speak-permissions t)
             (wire (emacsvox-agent-shell-test--check-response-marks
                    (lambda () (interactive)
                      (emacsvox-agent-shell-test--request-permission 42 title input)))))
        (should (= 2 (length (split-string wire "Apple"))))
        (should (string-search "Allow" wire))
        (should (string-search "Reject" wire))
        (should (equal (map-elt input 'command) plain))))))

(ert-deftest emacsvox-agent-shell-tool-and-thought-marks-survive-group-collapse ()
  "Read opted-in activity while respecting marks inside the rendered body."
  (require 'emacsvox-test-speech)
  (dolist (kind '(thought tool))
    (dolist (expanded '(nil t))
      (emacsvox-agent-shell-test--with-question
        (let ((voice-lock-mode t)
              (emacsvox-agent-shell-signal-processing nil)
              (emacsvox-agent-shell-speak-thought-process 'speak)
              (emacsvox-agent-shell-speak-tool-calls t)
              (emacsvox-agent-shell-tool-output-verbosity 'full)
              (agent-shell-thought-process-expand-by-default expanded)
              (agent-shell-tool-use-expand-by-default expanded)
              (words "Apple Pears Muted Mask Fern Lime"))
          (agent-shell--emit-event :event 'input-submitted)
          (setf (alist-get :active-requests agent-shell--state)
                '(((:method . "session/prompt") (:id . 12))))
          (add-hook 'agent-shell-section-functions
                    (lambda (_range) (emacsvox-agent-shell-test--mark-words)) -90 t)
          (emacsvox-agent-shell-test--check-response-marks
           (lambda ()
             (interactive)
             (let* ((tts-notify-process tts-speaker-process)
                    (update
                     (if (eq kind 'thought)
                         `((sessionUpdate . "agent_thought_chunk")
                           (content (type . "text") (text . ,words)))
                       `((sessionUpdate . "tool_call_update")
                         (toolCallId . "read") (title . "Read output") (status . "completed")
                         (content . [((type . "content")
                                      (content (type . "text") (text . ,words)))])))))
               (agent-shell--on-notification
                :state agent-shell--state
                :acp-notification `((method . "session/update") (params (update . ,update))))
               (when (eq kind 'thought)
                 (agent-shell--flush-stream-render agent-shell--state)
                 (agent-shell--emit-event
                  :event 'turn-complete :data '((:stop-reason . "end_turn"))))))))))))

(ert-deftest emacsvox-agent-shell-permission-button-keeps-current-marks ()
  "Check a real choice before and after Agent Shell removes the request."
  (require 'emacsvox-test-speech)
  (dolist (source '(rendered supplied))
    (emacsvox-agent-shell-test--with-question
      (let* ((voice-lock-mode t)
             (emacsvox-speak-messages t)
             (inhibit-message nil)
             (emacsvox-agent-shell-speak-permissions t)
             (choice (emacsvox-agent-shell-test--marked-event-text))
             response)
        (emacsvox-agent-shell--table-navigation-setup)
        (setq-local emacsvox-agent-shell-speech-level 'response)
        (emacsvox-agent-shell-test--request-permission
         3 "Read" '((command . "view"))
         (if (eq source 'rendered) (substring-no-properties choice) choice))
        (when (eq source 'rendered)
          (emacsvox-agent-shell-test--mark-words))
        (goto-char (point-min))
        (dolist (command '(agent-shell-jump-to-latest-permission-button-row
                           agent-shell-previous-permission-button))
          (when (eq command 'agent-shell-previous-permission-button)
            (call-interactively #'agent-shell-next-permission-button))
          (should (string-search "choice 1 of 2"
                                 (emacsvox-agent-shell-test--check-response-marks
                                  (lambda () (interactive) (call-interactively command))))))
        (cl-letf (((symbol-function 'acp-send-response)
                   (lambda (&rest args) (setq response (plist-get args :response)))))
          (let ((wire (emacsvox-agent-shell-test--check-response-marks
                       (lambda () (interactive)
                         (call-interactively (key-binding (kbd "RET")))))))
            (should (string-search "Permission granted" wire))
            (should (= 2 (length (split-string wire "Apple"))))
            (should (equal (map-elt response :request-id) 3))
            (should (equal (map-nested-elt response '(:result outcome optionId)) "allow"))
            (should-not (gethash 3 emacsvox-agent-shell--permission-action-cache))))))))

(ert-deftest emacsvox-agent-shell-permission-initial-input ()
  "Distinguish focused requests without reading arbitrary input or repeating it."
  (emacsvox-agent-shell-test--with-question
    (pcase-dolist
        (`(,id ,title ,input ,expected)
         '((1 "Bash" ((command . "echo alpha")) "echo alpha")
           (2 "Bash" ((command . ["echo" "beta"])) "echo beta")
           (3 "Read" ((path . "src/sample.el") (token . "hidden")) "src/sample.el")
           (4 "Run echo gamma" ((command_line . "echo gamma")) "echo gamma")
           (5 "Edit" ((other . "hidden")) "Inspect")
           (6 "Bash" nil "Inspect")
           (7 "Fetch" ((url . "https://example.org/sample")) "https://example.org/sample")))
      (let* ((speech (emacsvox-agent-shell-test--question-speech
                      (emacsvox-agent-shell-test--capture-events
                        (emacsvox-agent-shell-test--request-permission id title input))))
             (words (car speech)))
        (should (length= speech 1))
        (should (string-match-p (regexp-quote expected) words))
        (should-not (string-match-p (regexp-quote expected) words
                                    (+ (string-match-p (regexp-quote expected) words)
                                       (length expected))))
        (should (string-match-p "Choice 1: Allow" words))
        (should-not (string-match-p "hidden" words))))))

(defun emacsvox-agent-shell-test--permission-update (type id fields)
  "Send a tool notification of TYPE with ID and FIELDS and return its speech."
  (emacsvox-agent-shell-test--question-speech
   (emacsvox-agent-shell-test--capture-events
     (agent-shell--on-notification
      :state agent-shell--state :acp-notification
      `((method . "session/update")
        (params (sessionId . "test-session")
                (update (sessionUpdate . ,type) (toolCallId . ,(format "call-%d" id))
                        (status . "pending") ,@fields)))))))

(ert-deftest emacsvox-agent-shell-permission-prefers-request-input ()
  "Read the operation in the permission even when the original tool differed."
  (emacsvox-agent-shell-test--with-question
    (setq-local emacsvox-agent-shell-speech-level 'response)
    (pcase-dolist
        (`(,id ,title ,earlier ,input ,expected)
         '((1 "Bash" ((rawInput (command . "echo old"))) ((command . "echo current")) "echo current")
           (2 "Read" ((locations . [((path . "old.el"))])) ((path . "current.el")) "current.el")))
      (emacsvox-agent-shell-test--permission-update
       "tool_call" id `((title . ,title) (kind . "execute") ,@earlier))
      (let ((speech (emacsvox-agent-shell-test--question-speech
                     (emacsvox-agent-shell-test--capture-events
                       (emacsvox-agent-shell-test--request-permission id title input)
                       (call-interactively #'agent-shell-jump-to-latest-permission-button-row)))))
        (should (length= speech 2))
        (dolist (words speech)
          (should (string-match-p (regexp-quote expected) words))
          (should-not (string-match-p "old" words))))
      (should-not (emacsvox-agent-shell-test--permission-update
                   "tool_call_update" id `((rawInput . ,input)))))))

(ert-deftest emacsvox-agent-shell-permission-diff-updates ()
  "Warn once per change to a pending diff without reading the file contents."
  (emacsvox-agent-shell-test--with-question
    (setq-local emacsvox-agent-shell-speech-level 'response)
    (emacsvox-agent-shell-test--capture-events
      (emacsvox-agent-shell-test--request-permission 3 "Edit" nil))
    (pcase-dolist (`(,path ,change ,warn)
                   '(("sample.el" "private A" t) ("sample.el" "private A" nil)
                     ("other.el" "private A" t) ("other.el" "private B" t)))
      (let ((speech (emacsvox-agent-shell-test--permission-update
                     "tool_call_update" 3
                     `((content . [((type . "diff") (path . ,path)
                                    (oldText . "private") (newText . ,change))])))))
        (if (not warn)
            (should-not speech)
          (should (length= speech 1))
          (should (string-prefix-p "Permission details changed." (car speech)))
          (should (string-match-p (regexp-quote path) (car speech)))
          (should-not (string-match-p "private" (car speech))))))))

(ert-deftest emacsvox-agent-shell-permission-background-input ()
  "Keep structured arguments out of initial and updated background alerts."
  (emacsvox-agent-shell-test--with-question
    (let ((speech
           (emacsvox-agent-shell-test--question-speech
            (emacsvox-agent-shell-test--capture-events
              (cl-letf (((symbol-function 'emacsvox-agent-shell--session-focused-p) #'ignore))
                (emacsvox-agent-shell-test--request-permission
                 1 "Bash echo alpha" '((command . "echo alpha")))
                (agent-shell--emit-event
                 :event 'tool-call-update
                 :data '((:tool-call-id . "call-1")
                         (:tool-call (:title . "Bash") (:command . "echo beta")))))))))
      (should (length= speech 2))
      (should (string-match-p "Permission request" (car speech)))
      (should (string-match-p "Permission details changed" (cadr speech)))
      (should-not (string-match-p "echo" (string-join speech))))))

(ert-deftest emacsvox-agent-shell-permission-background-labels ()
  "A command in a provider title or choice stays private on another frame."
  (emacsvox-agent-shell-test--with-question
    (let ((speech
           (emacsvox-agent-shell-test--question-speech
            (emacsvox-agent-shell-test--capture-events
              (cl-letf (((symbol-function 'emacsvox-agent-shell--session-focused-p) #'ignore))
                (agent-shell--emit-event
                 :event 'permission-request
                 :data '((:request-id . 17)
                         (:tool-call (:title . "Run echo alpha")
                                     (:permission-actions ((:kind . "allow_once") (:option-id . "y")
                                                           (:option . "Allow echo alpha"))))))
                (agent-shell--emit-event :event 'permission-response
                                         :data '((:request-id . 17) (:option-id . "y"))))))))
      (should (length= speech 2))
      (should (string-match-p "Permission request" (car speech)))
      (should (string-match-p "Permission granted" (cadr speech)))
      (should-not (string-match-p "echo alpha" (string-join speech))))))

(ert-deftest emacsvox-agent-shell-permission-transport-small-budget ()
  "Send the local cue to a frame and release its subscription on exit."
  (let* ((frame (selected-frame))
         (before (copy-sequence (frame-parameter frame 'emacsvox-agent-shell-buffers)))
         (protected (advice-member-p #'emacsvox-agent-shell--protected-frame-stop 'tts-stop)))
    (emacsvox-agent-shell-test--with-question
      (emacsvox-agent-shell-subscribe-frame (current-buffer) frame)
      (let* ((emacsvox-agent-shell-automatic-content-max-characters 1)
             captured
             (emacsvox-agent-shell-frame-permission-functions
              (list (lambda (_frame _key text) (push text captured)))))
        (emacsvox-agent-shell-test--request-permission 1 "Bash" '((command . "echo alpha")))
        (should (length= captured 1))
        (should (string-match-p "Permission request.*[Rr]eview" (car captured)))
        (should-not (string-match-p "echo" (car captured)))))
    (should (equal before (frame-parameter frame 'emacsvox-agent-shell-buffers)))
    (should (eq (not protected)
                (not (advice-member-p #'emacsvox-agent-shell--protected-frame-stop 'tts-stop))))))

(ert-deftest emacsvox-agent-shell-urgent-small-budget ()
  "Small limits retain a local cue to inspect the pending decision."
  (dolist (limit '(1 50 100))
    (emacsvox-agent-shell-test--with-question
      (let* ((emacsvox-agent-shell-automatic-content-max-characters limit)
             (speech (emacsvox-agent-shell-test--question-speech
                      (emacsvox-agent-shell-test--capture-events
                        (emacsvox-agent-shell-test--request-permission
                         1 "Bash" (list (cons 'command (make-string 200 ?a))))
                        (agent-shell--on-request
                         :state agent-shell--state
                         :acp-request (emacsvox-agent-shell-test--question-request))))))
        (should (string-match-p "Permission request.*[Rr]eview" (car speech)))
        (should (string-match-p "Answer needed.*C-c q" (cadr speech)))
        (should-not (string-match-p "aaaaa" (car speech)))))))

(defun emacsvox-agent-shell-test--word-question (slot words)
  "Render a real question with WORDS in SLOT."
  (let* ((request (emacsvox-agent-shell-test--question-request))
         (params (map-elt request 'params))
         (fields (map-nested-elt params '(requestedSchema properties)))
         (dest (map-elt fields 'destination)))
    (pcase slot
      ('prompt (setf (map-elt params 'message) words))
      ('heading (setf (map-elt dest 'title) words))
      ('description
       (setf (map-elt dest 'description) words
             (map-elt fields 'destination) dest))
      ('option (setf (map-elt (aref (map-elt dest 'oneOf) 0) 'title) words))
      ('toggle (setf (map-elt (map-elt fields 'backup) 'title) words)))
    (agent-shell--on-request :state agent-shell--state :acp-request request)))

(defun emacsvox-agent-shell-test--read-marked-question (slot)
  "Jump to SLOT or use Tab to read its control, checking speech and records."
  (emacsvox-agent-shell-test--check-response-marks
   (lambda ()
     (interactive)
     (if (eq slot 'prompt)
         (call-interactively #'emacsvox-agent-shell-jump-to-pending-question)
       (if (eq slot 'toggle)
           (emacsvox-agent-shell-test--question-goto 'toggle "backup")
         (emacsvox-agent-shell-test--question-goto 'select "destination" "local"))
       (backward-char)
       (call-interactively #'agent-shell-elicitation-next-field)))))

(ert-deftest emacsvox-agent-shell-questions-keep-marks-after-expiry ()
  "Read supplied marks in the prompt, controls and expired form."
  (require 'emacsvox-test-speech)
  (dolist (slot '(prompt description heading option toggle))
    (emacsvox-agent-shell-test--with-question
      (let ((voice-lock-mode t))
        (emacsvox-agent-shell-test--word-question
         slot (emacsvox-agent-shell-test--marked-event-text))
        (let ((wire (emacsvox-agent-shell-test--read-marked-question slot)))
          (should (= 2 (length (split-string wire "Apple"))))
          (unless (eq slot 'prompt)
            (should (string-search (if (eq slot 'toggle) "unchecked" "unselected") wire))
            (setf (map-elt agent-shell--state :elicitations) nil)
            (setq wire (emacsvox-agent-shell-test--read-marked-question slot))
            (should (string-search "Question expired" wire))
            (should (= 2 (length (split-string wire "Apple"))))))))))

(ert-deftest emacsvox-agent-shell-question-reads-current-marks ()
  "Read overlays added after rendering, without changing the form."
  (require 'emacsvox-test-speech)
  (dolist (slot '(prompt description heading option toggle))
    (emacsvox-agent-shell-test--with-question
      (let ((voice-lock-mode t)
            (words "Apple Pears Muted Mask Fern Lime"))
        (emacsvox-agent-shell-test--word-question slot words)
        (emacsvox-agent-shell-test--mark-words)
        (emacsvox-agent-shell-test--read-marked-question slot)
        (unless (eq slot 'prompt)
          (should (equal (map-nested-elt (cadr (emacsvox-agent-shell--question-at-point))
                                         '(:values "destination")) "remote"))
          (setf (map-elt agent-shell--state :elicitations) nil)
          (should (string-search "Question expired"
                                 (emacsvox-agent-shell-test--read-marked-question slot))))))))

(ert-deftest emacsvox-agent-shell-question-reads-marked-answer-at-its-own-control ()
  "Do not borrow the visibility or masks of identical text in another field."
  (require 'emacsvox-test-speech)
  (emacsvox-agent-shell-test--with-question
    (let ((voice-lock-mode t)
          (words "Apple Pears Muted Mask Fern Lime"))
      (emacsvox-agent-shell-test--word-question 'option words)
      (emacsvox-agent-shell-test--question-goto 'read "note")
      (cl-letf (((symbol-function 'agent-shell-elicitation--read-value) (lambda (&rest _) words)))
        (call-interactively #'agent-shell-elicitation-act))
      (save-restriction
        (narrow-to-region (line-beginning-position) (line-end-position))
        (emacsvox-agent-shell-test--mark-words))
      (emacsvox-agent-shell-test--question-goto 'read "note")
      (backward-char)
      (emacsvox-agent-shell-test--check-response-marks
       (lambda () (interactive) (call-interactively #'agent-shell-elicitation-next-field)))
      (emacsvox-agent-shell-test--question-goto 'select "destination" "local")
      (backward-char)
      (let ((out (emacsvox-test--command-output #'agent-shell-elicitation-next-field)))
        (should (string-search words (car out))))
      (should (equal (map-nested-elt (cadr (emacsvox-agent-shell--question-at-point))
                                     '(:values "note")) words)))))

(ert-deftest emacsvox-agent-shell-question-redraw-preserves-unchanged-fields ()
  "Check speech and the outgoing data after Return inserts a preview."
  (require 'emacsvox-test-speech)
  (dolist (slot '(prompt description option toggle))
    (emacsvox-agent-shell-test--with-question
      (let* ((voice-lock-mode t)
             (words "Apple Pears Muted Mask Fern Lime")
             (act (lambda () (interactive) (call-interactively #'agent-shell-elicitation-act))))
        (emacsvox-agent-shell-test--word-question slot words)
        (emacsvox-agent-shell-test--mark-words)
        (emacsvox-agent-shell-test--question-goto 'select "destination" "local")
        (let* ((out (emacsvox-test--command-output act))
               (wire (car out)))
          (when (eq slot 'option)
            (emacsvox-test--check-live-only out "Pears")
            (should (string-search "hidden password" wire))
            (should-not (string-match-p "Mask\\|Muted" wire)))
          (should (string-search "Keep files on this machine" wire)))
        (should (equal (map-nested-elt (cadr (emacsvox-agent-shell--question-at-point))
                                       '(:values "destination")) "local"))
        (save-excursion
          (goto-char (point-min))
          (search-forward words)
          (search-backward "Fern")
          (should-not (invisible-p (point)))
          ;; Reapply just this fold.  The other marks must survive the redraw.
          (overlay-put (make-overlay (point) (+ 4 (point))) 'invisible t))
        (emacsvox-agent-shell-test--read-marked-question slot)))))

(ert-deftest emacsvox-agent-shell-question-redraw-keeps-new-answer-distinct ()
  "Editing an answer must not transfer old masks onto different text."
  (require 'emacsvox-test-speech)
  (emacsvox-agent-shell-test--with-question
    (let ((voice-lock-mode t)
          (value "Apple Pears Muted Mask Fern Lime"))
      (emacsvox-agent-shell-test--word-question 'prompt "Pick")
      (emacsvox-agent-shell-test--question-goto 'read "note")
      (cl-letf (((symbol-function 'agent-shell-elicitation--read-value)
                 (lambda (&rest _) value)))
        (call-interactively #'agent-shell-elicitation-act)
        (emacsvox-agent-shell-test--mark-words)
        (setq value "Apple Pears Muted Mint Fern Lime")
        (let ((out (emacsvox-test--command-output #'agent-shell-elicitation-act)))
          (should (string-search value (car out)))
          (should (string-search "Pears" (prin1-to-string (cdr out)))))))))

(ert-deftest emacsvox-agent-shell-question-submission-protects-the-rendered-summary ()
  "Keep marks in the summary while sending the original answer."
  (require 'emacsvox-test-speech)
  (dolist (slot '(prompt heading option toggle read))
    (emacsvox-agent-shell-test--with-question
      (let* ((voice-lock-mode t)
             (words "Apple Pears Muted Mask Fern Lime")
             (note (if (eq slot 'read) words "Yes"))
             response)
        (emacsvox-agent-shell-test--word-question slot words)
        (emacsvox-agent-shell-test--question-goto 'select "destination" "local")
        (call-interactively #'agent-shell-elicitation-act)
        (emacsvox-agent-shell-test--question-goto 'toggle "backup")
        (call-interactively #'agent-shell-elicitation-act)
        (emacsvox-agent-shell-test--question-goto 'read "note")
        (cl-letf (((symbol-function 'agent-shell-elicitation--read-value) (lambda (&rest _) note)))
          (call-interactively #'agent-shell-elicitation-act))
        (emacsvox-agent-shell-test--mark-words)
        (emacsvox-agent-shell-test--question-goto 'submit)
        (cl-letf (((symbol-function 'acp-send-response)
                   (lambda (&rest args) (setq response (plist-get args :response)))))
          (call-interactively #'agent-shell-elicitation-act))
        (should (equal (map-elt response :request-id) 123))
        (should (equal (map-nested-elt response '(:result action)) "accept"))
        (let ((content (map-nested-elt response '(:result content))))
          (should (equal (map-elt content 'destination) "local"))
          (should (eq (map-elt content 'backup) t))
          (should (equal-including-properties (map-elt content 'note) note))
          (should-not (text-properties-at 6 words)))
        (goto-char (point-min))
        (search-forward words)
        (search-backward "Fern")
        (should-not (invisible-p (point)))
        (overlay-put (make-overlay (point) (+ 4 (point))) 'invisible t)
        (emacsvox-agent-shell-test--check-response-marks #'emacsvox-speak-line)))))

(ert-deftest emacsvox-agent-shell-header-and-status-preserve-speech-marks ()
  "Keep protection through brief focus, full review and notifications."
  (require 'emacsvox-test-speech)
  (dolist (kind '(brief full agent model project session label rename-error))
    (emacsvox-agent-shell-test--with-question
      (let ((words (emacsvox-agent-shell-test--marked-event-text))
            (voice-lock-mode t)
            (agent-shell-show-session-id t)
            (header-line-format " ")
            request)
        (setf (map-elt (map-elt agent-shell--state :agent-config) :buffer-name)
              (if (eq kind 'agent) words "Clerk")
              (map-elt (map-elt agent-shell--state :session) :title)
              (if (memq kind '(brief full)) words "New task"))
        (when (eq kind 'session)
          (setf (map-elt (map-elt agent-shell--state :session) :id) words))
        (map-put! agent-shell--state :base-buffer-name (if (eq kind 'label) words "Clerk<2>"))
        (map-put! agent-shell--state :supports-session-set-title t)
        (cl-letf (((symbol-function 'agent-shell--project-name)
                   (lambda () (if (eq kind 'project) words "Example")))
                  ((symbol-function 'agent-shell-get-model-name)
                   (lambda (_) (if (eq kind 'model) words "Local")))
                  ((symbol-function 'read-string) (lambda (&rest _) "New title"))
                  ((symbol-function 'acp-send-request) (lambda (&rest args) (setq request args))))
          (emacsvox-agent-shell-test--check-response-marks
           (lambda ()
             (interactive)
             (let ((tts-notify-process tts-speaker-process))
               (pcase kind
                 ('brief (call-interactively #'emacsvox-speak-header-line))
                 ('label
                  (cl-letf (((symbol-function 'emacsvox-agent-shell--session-focused-p) #'ignore))
                    (emacsvox-agent-shell--notify-event "Done." '(:role agent-session))))
                 ('rename-error
                  (call-interactively #'agent-shell-rename-session)
                  (funcall (plist-get request :on-failure) (list (cons 'message words)) nil))
                 (_ (call-interactively #'emacsvox-agent-shell-speak-header)))))))))))

(ert-deftest emacsvox-agent-shell-jump-to-pending-question ()
  "Skip settled forms, preserve the draft, and speak once for each jump."
  (emacsvox-agent-shell-test--with-question
    (emacsvox-agent-shell--table-navigation-setup)
    (dolist (entry '((1 . "First question?") (2 . "Second question?") (3 . "Last question?")))
      (let ((request (emacsvox-agent-shell-test--question-request)))
        (setf (alist-get 'id request) (car entry)
              (alist-get 'message (alist-get 'params request)) (cdr entry))
        (emacsvox-agent-shell-test--capture-events
          (agent-shell--on-request :state agent-shell--state :acp-request request))))
    (cl-flet ((decline (id)
                (emacsvox-agent-shell-test--capture-events
                  (agent-shell-elicitation--respond :state agent-shell--state :id id :action 'decline)))
              (jump ()
                (emacsvox-agent-shell-test--question-speech
                 (emacsvox-agent-shell-test--capture-events (execute-kbd-macro (kbd "C-c q"))))))
      (decline 3)
      (goto-char (point-max))
      (let ((inhibit-read-only t)) (insert "\nUnsent draft"))
      (should (equal (jump) '("Second question?")))
      (should (string-match-p "Second question?" (ems--this-line)))
      (decline 2)
      (should (equal (jump) '("First question?")))
      (decline 1)
      (goto-char (point-max))
      (backward-char 3)
      (let ((origin (point)))
        (should (equal (jump) '("No pending question.")))
        (should (= origin (point)))
        (should (string-suffix-p "Unsent draft" (buffer-string)))))))

(ert-deftest emacsvox-agent-shell-question-arrival-respects-focus-and-quiet ()
  "A question announces once, on the appropriate lane, unless speech is quiet."
  (dolist (focused '(nil t))
    (dolist (level '(quiet notify))
      (emacsvox-agent-shell-test--with-question
        (let ((emacsvox-agent-shell-speech-level level) delivered)
          (cl-letf (((symbol-function 'emacsvox-agent-shell--session-focused-p)
                     (lambda (&optional _) focused))
                    ((symbol-function 'emacsvox-agent-shell--submit-automatic-text-feedback)
                     (lambda (text facts &rest _) (push (list 'main text facts) delivered)))
                    ((symbol-function 'emacsvox-agent-shell--notify-background)
                     (lambda (facts _occasion _icon text) (push (list 'background text facts) delivered)))
                    ((symbol-function 'tts-stop) #'ignore))
            (agent-shell--on-request :state agent-shell--state
                                    :acp-request (emacsvox-agent-shell-test--question-request)))
          (cl-letf (((symbol-function 'shell-maker-busy) (lambda () t)))
            (should (equal "Waiting for an answer."
                           (emacsvox-agent-shell--live-prompt-state-speech))))
          (if (eq level 'quiet) (should-not delivered)
            (should (= 1 (length delivered)))
            (should (eq (caar delivered) (if focused 'main 'background)))
            (should (string-match-p "Answer needed.*Choose a destination" (cadar delivered)))
            (should (eq 'agent-question (plist-get (nth 2 (car delivered)) :role)))))))))

(ert-deftest emacsvox-agent-shell-pending-question-from-viewport ()
  "Stay on a page showing the form, or open its shell in the same window."
  (emacsvox-agent-shell-test--with-question
    (emacsvox-agent-shell-test--capture-events
      (agent-shell--on-request :state agent-shell--state
                              :acp-request (emacsvox-agent-shell-test--question-request)))
    (let ((shell (current-buffer)) (rendered (buffer-string)) (window (selected-window)))
      (dolist (view '(current-page earlier-page editor))
        (with-temp-buffer
          (let ((viewport (current-buffer)))
            (insert (if (eq view 'current-page) rendered "Existing text"))
            (setq major-mode (if (eq view 'editor) 'agent-shell-viewport-edit-mode
                               'agent-shell-viewport-view-mode))
            (use-local-map (symbol-value (intern (format "%s-map" major-mode))))
            (switch-to-buffer viewport)
            (emacsvox-agent-shell--table-navigation-setup)
            (cl-letf (((symbol-function 'agent-shell-shell-buffer) (lambda (&rest _) shell)))
              (should (equal '("Choose a destination")
                             (emacsvox-agent-shell-test--question-speech
                              (emacsvox-agent-shell-test--capture-events
                                (execute-kbd-macro (kbd "C-c q")))))))
            (should (eq (selected-window) window))
            (should (eq (window-buffer window) (if (eq view 'current-page) viewport shell)))
            (when (eq view 'editor)
              (with-current-buffer viewport (should (equal (buffer-string) "Existing text"))))))))))

(ert-deftest emacsvox-agent-shell-question-controls-confirm-state-and-preview ()
  "Choices, checkboxes, edits and previews speak confirmed semantic values."
  (emacsvox-agent-shell-test--with-question
    (emacsvox-agent-shell-test--capture-events
      (agent-shell--on-request :state agent-shell--state
                              :acp-request (emacsvox-agent-shell-test--question-request)))
    (emacsvox-agent-shell-test--question-goto 'select "destination" "local")
    (should (eq (key-binding (kbd "RET")) 'agent-shell-elicitation-act))
    (let ((speech (emacsvox-agent-shell-test--question-speech
                   (emacsvox-agent-shell-test--capture-events
                     (execute-kbd-macro (kbd "RET"))))))
      (should (= 1 (length speech)))
      (should (string-prefix-p "Local, selected" (car speech)))
      (should-not (string-match-p "Destination" (car speech)))
      (should (string-match-p "Keep files on this machine" (car speech))))
    (emacsvox-agent-shell-test--question-goto 'toggle "backup")
    (dotimes (index 2)
      (let ((speech (emacsvox-agent-shell-test--question-speech
                     (emacsvox-agent-shell-test--capture-events
                       (execute-kbd-macro (kbd "RET"))))))
        (should (= 1 (length speech)))
        (should (string-match-p (if (zerop index) "Backup, checked" "Backup, unchecked")
                                (car speech)))))
    (emacsvox-agent-shell-test--question-goto 'read "note")
    (cl-letf (((symbol-function 'agent-shell-elicitation--read-value)
               (lambda (&rest _) "Use the archive")))
      (let ((speech (emacsvox-agent-shell-test--question-speech
                     (emacsvox-agent-shell-test--capture-events
                       (execute-kbd-macro (kbd "RET"))))))
        (should (= 1 (length speech)))
        (should (string-prefix-p "Use the archive" (car speech)))
        (should-not (string-match-p "Note, optional" (car speech)))))
    (emacsvox-agent-shell-test--question-goto 'submit)
    (let ((speech (emacsvox-agent-shell-test--question-speech
                   (emacsvox-agent-shell-test--capture-events
                     (execute-kbd-macro (kbd "RET"))))))
      (should (equal speech '("Answers sent."))))))

(ert-deftest emacsvox-agent-shell-permission-next-pending-control ()
  "Identify the next request and choice only when Agent Shell moves there."
  (dolist (pair '((permission permission) (permission form) (form permission)))
    (emacsvox-agent-shell-test--with-question
      (emacsvox-agent-shell--table-navigation-setup)
      (emacsvox-agent-shell-test--capture-events
        (cl-loop for kind in pair for id from 1 do
                 (if (eq kind 'permission)
                     (emacsvox-agent-shell-test--request-permission
                      id "Bash" (list (cons 'command (format "echo sample-%d" id))))
                   (agent-shell--on-request
                    :state agent-shell--state
                    :acp-request (emacsvox-agent-shell-test--question-request)))))
      (if (eq (cadr pair) 'form)
          (emacsvox-agent-shell-test--question-goto 'submit)
        (agent-shell-jump-to-latest-permission-button-row))
      (let* ((submissions
              (seq-filter (lambda (item) (eq (car item) 'submit))
                          (emacsvox-agent-shell-test--capture-presentations
                            (execute-kbd-macro (kbd "RET")))))
             (speech (mapcar #'cadr submissions)))
        (should (equal (car speech) (if (eq (cadr pair) 'form)
                                        "Answers sent." "Permission granted: Allow.")))
        (if (or (equal pair '(permission permission))
                (fboundp 'agent-shell--jump-to-latest-pending-prompt-in-all-buffers))
            (progn
              (should (length= speech 2))
              ;; Navigation would stop the confirmation immediately.
              (dolist (item submissions)
                (should (eq (emacsvox-aural-interruption-policy-for 'main (nth 4 item)) 'none)))
              (if (eq (car pair) 'permission)
                  (progn
                    (should (get-text-property (point) 'agent-shell-permission-button))
                    (should (string-match-p "echo sample-1.*Allow, choice 1" (cadr speech)))
                    (let ((next (emacsvox-agent-shell-test--capture-presentations
                                  (execute-kbd-macro (kbd "TAB")))))
                      (should (eq (emacsvox-aural-interruption-policy-for
                                   'main (nth 4 (assq 'submit next))) 'lane))))
                (should (get-text-property (point) 'agent-shell-elicitation-control))
                (should (string-match-p "Choose a destination.*Destination, required" (cadr speech)))))
          (should (length= speech 1)))))))

(ert-deftest emacsvox-agent-shell-permission-reject-and-cancel ()
  "Return rejects a request. The interrupt binding cancels it instead."
  (dolist (key '("RET" "C-c C-c"))
    (emacsvox-agent-shell-test--with-question
      (emacsvox-agent-shell--table-navigation-setup)
      (emacsvox-agent-shell-test--capture-events
        (dotimes (i 2)
          (emacsvox-agent-shell-test--request-permission (1+ i) "Read" '((path . "sample")))))
      (let ((hint (emacsvox-agent-shell-test--question-speech
                   (emacsvox-agent-shell-test--capture-events (execute-kbd-macro (kbd "TAB")))))
            sent cancelled)
        (should (string-match-p "Return to reject.*C-c C-c cancels.*stop the turn" (car hint)))
        (cl-letf (((symbol-function 'acp-send-response)
                   (lambda (&rest args)
                     (let ((outcome (map-nested-elt (plist-get args :response) '(:result outcome))))
                       (push (or (map-elt outcome 'optionId) (map-elt outcome 'outcome)) sent))))
                  ((symbol-function 'acp-send-notification)
                   (lambda (&rest args) (push (map-elt (plist-get args :notification) :method) cancelled))))
          (let ((speech (emacsvox-agent-shell-test--question-speech
                         (emacsvox-agent-shell-test--capture-events (execute-kbd-macro (kbd key))))))
            (should-not (string-match-p "Allow" (string-join speech)))))
        (should (equal sent (list "cancelled" (if (equal key "RET") "reject" "cancelled"))))
        (should (equal cancelled '("session/cancel")))
        (should (equal '("No pending permission.")
                       (emacsvox-agent-shell-test--question-speech
                        (emacsvox-agent-shell-test--capture-events
                          (call-interactively #'agent-shell-jump-to-latest-permission-button-row)))))))))

(ert-deftest emacsvox-agent-shell-question-decline-consequences ()
  "Describe whether declining interrupts other pending questions."
  (emacsvox-agent-shell-test--with-question
    (dolist (id '(100 101))
      (let ((request (emacsvox-agent-shell-test--question-request)))
        (setf (map-elt request 'id) id)
        (emacsvox-agent-shell-test--capture-events
          (agent-shell--on-request :state agent-shell--state :acp-request request))))
    (emacsvox-agent-shell-test--question-goto 'decline)
    (let ((hint (car (emacsvox-agent-shell-test--question-speech
                      (emacsvox-agent-shell-test--capture-events
                        (emacsvox-agent-shell--question-feedback)))))
          (stops (version<= "1.0.6" agent-shell--version)) sent)
      (should (eq (and (string-match-p "stop the turn" hint) t) stops))
      (cl-letf (((symbol-function 'acp-send-notification)
                 (lambda (&rest args) (push (map-elt (plist-get args :notification) :method) sent))))
        (emacsvox-agent-shell-test--capture-events (execute-kbd-macro (kbd "RET"))))
      (should (equal sent (and stops '("session/cancel"))))
      (should (eq (map-nested-elt agent-shell--state '(:elicitations 101 :status))
                  (if stops 'cancelled 'pending))))))

(when (fboundp 'agent-shell--jump-to-latest-pending-prompt-in-all-buffers)
  (ert-deftest emacsvox-agent-shell-question-next-pending-form ()
    "Submitting a form announces the answer and the next pending control."
    (emacsvox-agent-shell-test--with-question
      (dolist (id '(100 101))
        (let ((request (emacsvox-agent-shell-test--question-request)))
          (setf (map-elt request 'id) id
                (map-elt (map-elt request 'params) 'message) (format "Where to copy file %d?" id))
          (emacsvox-agent-shell-test--capture-events
            (agent-shell--on-request :state agent-shell--state :acp-request request))))
      (emacsvox-agent-shell-test--question-goto 'submit)
      (let ((speech (emacsvox-agent-shell-test--question-speech
                     (emacsvox-agent-shell-test--capture-events
                       (execute-kbd-macro (kbd "RET"))))))
        (should (equal (car speech) "Answers sent."))
        (should (= (length speech) 2))
        (should (string-match-p "Where to copy file 101.*Destination, required" (cadr speech)))
        (should (equal 101 (map-elt (get-text-property
                                     (point) 'agent-shell-elicitation-control) :id)))))))

(ert-deftest emacsvox-agent-shell-question-links-select-or-open ()
  "RET chooses a linked answer; C-u RET opens its URL without choosing."
  (dolist (title '("https://example.invalid/choice — use this site"
                   "[Use this site](https://example.invalid/choice)"))
    (dolist (viewport '(nil t))
      (emacsvox-agent-shell-test--with-question
        (let ((request (emacsvox-agent-shell-test--question-request)))
          (setf (map-elt (aref (map-nested-elt
                               request '(params requestedSchema properties destination oneOf))
                              0)
                        'title)
                title)
          (emacsvox-agent-shell-test--capture-events
            (agent-shell--on-request :state agent-shell--state :acp-request request)))
        (let ((shell (current-buffer))
              (contents (buffer-string))
              visited)
          (with-temp-buffer
            (insert contents)
            (setq major-mode (if viewport 'agent-shell-viewport-view-mode 'agent-shell-mode))
            (use-local-map (if viewport agent-shell-viewport-view-mode-map agent-shell-mode-map))
            (switch-to-buffer (current-buffer))
            (cl-letf (((symbol-function 'emacsvox-agent-shell--session-buffer) (lambda (&optional _) shell))
                      ((symbol-function 'agent-shell-elicitation--shell-buffer) (lambda () shell))
                      ((symbol-function 'browse-url) (lambda (url &rest _) (push url visited))))
              (emacsvox-agent-shell-test--question-goto 'select "destination" "local")
              (let* ((start (point))
                     (end (next-single-property-change start 'agent-shell-elicitation-control nil (point-max)))
                     (url (text-property-not-all start end 'agent-shell-markdown-url nil))
                     (form (cadr (emacsvox-agent-shell--question-at-point))))
                (should url)
                (let ((speech (emacsvox-agent-shell-test--question-speech
                               (emacsvox-agent-shell-test--capture-events
                                 (funcall-interactively #'emacsvox-agent-shell-next-link)))))
                  (should (= (point) url))
                  (should (= 1 (length speech)))
                  (should (string-match-p "Return to select" (car speech)))
                  (should (string-match-p "C-u Return to open link" (car speech))))
                (should (eq (key-binding (kbd "RET")) 'agent-shell-elicitation-act))
                (should (eq (key-binding [mouse-1]) 'agent-shell-elicitation-act))
                (should (string-match-p "C-u RET opens link" (get-text-property (point) 'help-echo)))
                (let (hint)
                  (cl-letf (((symbol-function 'message) (lambda (format &rest args) (setq hint (apply #'format format args)))))
                    (dolist (sensor (get-text-property (point) 'cursor-sensor-functions))
                      (funcall sensor nil nil 'entered)))
                  (should (string-match-p "pick this option" hint))
                  (should-not (string-match-p "open:" hint)))
                (let ((speech (emacsvox-agent-shell-test--question-speech
                               (emacsvox-agent-shell-test--capture-events
                                 (execute-kbd-macro
                                  (kbd (if (display-graphic-p) "C-u <return>" "C-u RET")))))))
                  (should-not speech))
                (should (equal visited '("https://example.invalid/choice")))
                (setq form (cadr (emacsvox-agent-shell--question-at-point)))
                (should (equal "remote" (map-nested-elt form '(:values "destination"))))
                (let ((speech (emacsvox-agent-shell-test--question-speech
                               (emacsvox-agent-shell-test--capture-events
                                 (execute-kbd-macro
                                  (kbd (if (display-graphic-p) "<return>" "RET")))))))
                  (should (= 1 (length speech)))
                  (should (string-match-p "selected" (car speech))))
                (setq form (cadr (emacsvox-agent-shell--question-at-point)))
                (should (equal "local" (map-nested-elt form '(:values "destination"))))
                (should (= 1 (length visited)))
                ;; A prefix on an ordinary control still selects it.
                (emacsvox-agent-shell-test--question-goto 'select "destination" "remote")
                (emacsvox-agent-shell-test--capture-events
                  (execute-kbd-macro (kbd "C-u RET")))
                (setq form (cadr (emacsvox-agent-shell--question-at-point)))
                (should (equal "remote" (map-nested-elt form '(:values "destination"))))
                (should (= 1 (length visited)))))))))))

(ert-deftest emacsvox-agent-shell-question-file-link-announces-buffer ()
  "C-u RET on an answer's file link announces the buffer without selecting."
  (require 'emacsvox-advice)
  (let ((file (make-temp-file "emacsvox-question-link-" nil ".txt" "Target\n")))
    (unwind-protect
        (emacsvox-agent-shell-test--with-question
          (let ((request (emacsvox-agent-shell-test--question-request)))
            (setf (map-elt (aref (map-nested-elt request '(params requestedSchema properties destination oneOf)) 0) 'title)
                  (format "[Target](%s)" file))
            (emacsvox-agent-shell-test--capture-events
              (agent-shell--on-request :state agent-shell--state :acp-request request)))
          (emacsvox-agent-shell-test--question-goto 'select "destination" "local")
          (let* ((shell (current-buffer))
                 (url (text-property-search-forward 'agent-shell-markdown-url file #'equal)))
            (should url)
            (goto-char (prop-match-beginning url))
            (let ((speech (emacsvox-agent-shell-test--question-speech
                           (emacsvox-agent-shell-test--capture-events
                             (execute-kbd-macro (kbd "C-u RET"))))))
              (should (equal (buffer-file-name) file))
              (should (equal speech (list (buffer-name)))))
            (with-current-buffer shell
              (should (equal "remote" (map-nested-elt
                                      (cadr (emacsvox-agent-shell--question-at-point))
                                      '(:values "destination")))))))
      (when-let* ((buffer (get-file-buffer file))) (kill-buffer buffer))
      (delete-file file))))

(ert-deftest emacsvox-agent-shell-question-inline-preview-keeps-literal-markdown ()
  "Inline preview text renders as code, including any literal Markdown links."
  (emacsvox-agent-shell-test--with-question
    (let ((request (emacsvox-agent-shell-test--question-request)))
      (setf (map-elt (map-nested-elt
                      (aref (map-nested-elt request '(params requestedSchema properties destination oneOf)) 0)
                      '(_meta _claude/askUserQuestionOption))
                     'preview)
            "See [the reference](https://example.invalid/preview).")
      (emacsvox-agent-shell-test--capture-events
        (agent-shell--on-request :state agent-shell--state :acp-request request))
      (emacsvox-agent-shell-test--question-goto 'select "destination" "local")
      (emacsvox-agent-shell-test--capture-events
        (execute-kbd-macro (kbd "RET")))
      (goto-char (point-min))
      (should-not (text-property-search-forward 'agent-shell-markdown-url "https://example.invalid/preview" #'equal))
      (search-forward "the reference")
      (should (get-text-property (point) 'agent-shell-markdown-source-block-body)))))

(ert-deftest emacsvox-agent-shell-question-navigation-shell-and-viewport ()
  "Both item navigation paths identify the question field and current state."
  (emacsvox-agent-shell-test--with-question
    (emacsvox-agent-shell-test--capture-events
      (agent-shell--on-request :state agent-shell--state
                              :acp-request (emacsvox-agent-shell-test--question-request)))
    (let ((shell (current-buffer))
          (contents (buffer-string)))
      (dolist (viewport '(nil t))
        (with-temp-buffer
          (insert contents)
          (setq major-mode (if viewport 'agent-shell-viewport-view-mode 'agent-shell-mode))
          (use-local-map (if viewport agent-shell-viewport-view-mode-map agent-shell-mode-map))
          (switch-to-buffer (current-buffer))
          (cl-letf (((symbol-function 'emacsvox-agent-shell--session-buffer) (lambda (&optional _) shell))
                    ((symbol-function 'agent-shell-viewport--prompt-start) (lambda () nil))
                    ((symbol-function 'agent-shell-viewport--response-start) (lambda () nil)))
            (emacsvox-agent-shell-test--question-goto 'select "destination" "local")
            (backward-char)
            (let ((speech (emacsvox-agent-shell-test--question-speech
                           (emacsvox-agent-shell-test--capture-events
                             (execute-kbd-macro (kbd "TAB"))))))
              (should (= 1 (length speech)))
              (should (string-match-p "Destination, required.*Local, unselected" (car speech))))
            (let ((speech (emacsvox-agent-shell-test--question-speech
                           (emacsvox-agent-shell-test--capture-events
                             (execute-kbd-macro (kbd "TAB"))))))
              (should (= 1 (length speech)))
              (should (string-match-p "Remote, selected" (car speech)))
              (should-not (string-match-p "Destination" (car speech))))
            (let ((speech (emacsvox-agent-shell-test--question-speech
                           (emacsvox-agent-shell-test--capture-events
                             (execute-kbd-macro (kbd "<backtab>"))))))
              (should (= 1 (length speech)))
              (should (string-match-p "Local, unselected" (car speech)))
              (should-not (string-match-p "Destination" (car speech))))
            (emacsvox-agent-shell-test--capture-events
              (execute-kbd-macro (kbd "TAB")))
            (let ((speech (emacsvox-agent-shell-test--question-speech
                           (emacsvox-agent-shell-test--capture-events
                             (execute-kbd-macro (kbd "TAB"))))))
              (should (= 1 (length speech)))
              (should (string-match-p "Backup, optional" (car speech))))))))))

(ert-deftest emacsvox-agent-shell-expired-question-keeps-reading-context ()
  "Expired controls retain field headings without offering live actions."
  (emacsvox-agent-shell-test--with-question
    (emacsvox-agent-shell-test--capture-events
      (agent-shell--on-request :state agent-shell--state
                              :acp-request (emacsvox-agent-shell-test--question-request)))
    (let ((shell (current-buffer))
          (contents (buffer-string)))
      (agent-shell-elicitation--clear :state agent-shell--state)
      (dolist (viewport '(nil t))
        (with-temp-buffer
          (insert contents)
          (setq major-mode (if viewport 'agent-shell-viewport-view-mode 'agent-shell-mode))
          (use-local-map (if viewport agent-shell-viewport-view-mode-map agent-shell-mode-map))
          (switch-to-buffer (current-buffer))
          (cl-letf (((symbol-function 'emacsvox-agent-shell--session-buffer) (lambda (&optional _) shell))
                    ((symbol-function 'agent-shell-elicitation--shell-buffer) (lambda () shell))
                    ((symbol-function 'agent-shell-viewport--prompt-start) (lambda () nil))
                    ((symbol-function 'agent-shell-viewport--response-start) (lambda () nil)))
            (emacsvox-agent-shell-test--question-goto 'select "destination" "local")
            (backward-char)
            (let ((speech (emacsvox-agent-shell-test--question-speech
                           (emacsvox-agent-shell-test--capture-events
                             (execute-kbd-macro (kbd "TAB"))))))
              (should (= 1 (length speech)))
              (should (string-match-p "Destination.*Local.*expired" (car speech)))
              (should-not (string-match-p "Press Return" (car speech))))
            (let ((speech (emacsvox-agent-shell-test--question-speech
                           (emacsvox-agent-shell-test--capture-events
                             (execute-kbd-macro (kbd "TAB"))))))
              (should (= 1 (length speech)))
              (should (string-match-p "Remote.*expired" (car speech)))
              (should-not (string-match-p "Destination\\|Press Return" (car speech))))
            (let ((speech (emacsvox-agent-shell-test--question-speech
                           (emacsvox-agent-shell-test--capture-events
                             (execute-kbd-macro (kbd "<backtab>"))))))
              (should (string-match-p "Local.*expired" (car speech)))
              (should-not (string-match-p "Destination" (car speech))))
            (let ((speech (emacsvox-agent-shell-test--question-speech
                           (emacsvox-agent-shell-test--capture-events
                             (execute-kbd-macro (kbd "TAB TAB"))))))
              (should (= 2 (length speech)))
              (should (string-match-p "Backup.*expired" (cadr speech))))
            (let ((speech (emacsvox-agent-shell-test--question-speech
                           (emacsvox-agent-shell-test--capture-events
                             (execute-kbd-macro (kbd "<backtab>"))))))
              (should (string-match-p "Destination.*Remote.*expired" (car speech))))
            (should-not (emacsvox-agent-shell--question-at-point))
            (should (eq (key-binding (kbd "RET")) 'agent-shell-elicitation-act))
            (emacsvox-agent-shell-test--capture-events
              (should-error (call-interactively #'agent-shell-elicitation-act)
                            :type 'user-error))
            (should (equal-including-properties contents (buffer-string)))))))))

(ert-deftest emacsvox-agent-shell-question-failure-and-cancellation ()
  "Missing required values and cancelled edits do not announce success."
  (emacsvox-agent-shell-test--with-question
    (let ((request (emacsvox-agent-shell-test--question-request)))
      (setf (map-elt (map-nested-elt request '(params requestedSchema)) 'required) ["note"])
      (emacsvox-agent-shell-test--capture-events
        (agent-shell--on-request :state agent-shell--state :acp-request request)))
    (emacsvox-agent-shell-test--question-goto 'submit)
    (let ((events (emacsvox-agent-shell-test--capture-events
                    (should-error (call-interactively #'agent-shell-elicitation-act)
                                  :type 'user-error))))
      (should-not (emacsvox-agent-shell-test--question-speech events)))
    (emacsvox-agent-shell-test--question-goto 'read "note")
    (cl-letf (((symbol-function 'agent-shell-elicitation--read-value)
               (lambda (&rest _) (signal 'quit nil))))
      (should-not
       (emacsvox-agent-shell-test--question-speech
        (emacsvox-agent-shell-test--capture-events
          (condition-case nil (call-interactively #'agent-shell-elicitation-act)
            (quit nil))))))
    (emacsvox-agent-shell-test--question-goto 'decline)
    (let ((emacsvox-agent-shell-speech-level 'quiet) notifications)
      ;; Newer agents also interrupt the turn.  Keep the real settlement
      ;; and interrupt paths, stopping only at the client boundary.
      (cl-letf (((symbol-function 'acp-send-notification)
                 (lambda (&rest args) (push (plist-get args :notification) notifications))))
        (should
         (equal '("Question declined.")
                (emacsvox-agent-shell-test--question-speech
                 (emacsvox-agent-shell-test--capture-events
                   (execute-kbd-macro (kbd "RET")))))))
      (should (eq 'declined (map-nested-elt agent-shell--state '(:elicitations 123 :status))))
      (when (version<= "1.0.6" agent-shell--version)
        (should (equal (mapcar (lambda (n) (map-elt n :method)) notifications)
                       '("session/cancel")))))))

(ert-deftest emacsvox-agent-shell-control-sensors-avoid-overlapping-notifications ()
  "Question and fold hints stay visible without a second voice on entry."
  (require 'emacsvox-advice)
  (emacsvox-agent-shell-test--with-question
    (emacsvox-agent-shell-test--capture-events
      (agent-shell--on-request :state agent-shell--state
                               :acp-request (emacsvox-agent-shell-test--question-request)))
    (let ((inhibit-read-only t))
      (goto-char (point-max))
      (insert "\n" (agent-shell-ui-make-foldable-text :text "Fold" :hint "toggle")))
    (dolist (mode '(agent-shell-mode agent-shell-viewport-view-mode))
      (let ((major-mode mode))
        (setq emacsvox-agent-shell--speech-control-active t)
        (cursor-sensor-mode 1)
        (dolist (action '(select toggle read submit decline fold))
          (goto-char (point-min))
          (cursor-sensor--detect)
          (if (eq action 'fold)
              (goto-char (- (point-max) 4))
            (emacsvox-agent-shell-test--question-goto action))
          (let ((emacsvox-speak-messages t) (emacsvox-last-message "")
                (ems--message-filter "Decrypting") (inhibit-message nil)
                (real-message (symbol-function 'message))
                (real-current-message (symbol-function 'current-message))
                echoed events)
            (setq events
                  (emacsvox-agent-shell-test--capture-events
                    (cl-letf (((symbol-function 'current-message)
                               (lambda () (if (display-graphic-p)
                                              (funcall real-current-message) echoed)))
                              ((symbol-function 'message)
                               (lambda (&rest arguments)
                                 (if (display-graphic-p)
                                     (let ((executing-kbd-macro nil))
                                       (apply real-message arguments)
                                       (setq echoed (funcall real-current-message)))
                                   (emacsvox--message-around
                                    (lambda (format-string &rest args)
                                      (setq echoed (apply #'format-message format-string args)))
                                    arguments)))))
                      ;; Redisplay can detect a sensor outside the current buffer.
                      (let ((window (selected-window)))
                        (with-temp-buffer (cursor-sensor--detect window)))
                      (should (string-match-p "\\`Press .+ to " echoed))
                      (should (equal ems--message-filter "Decrypting"))
                      ;; The same words outside automatic cursor feedback remain audible.
                      (setq emacsvox-last-message "")
                      (message "%s" echoed)
                      (message "Agent needs approval"))))
            (should (= 2 (length (seq-filter (lambda (event) (eq (car event) 'notify))
                                             events))))))))))

(ert-deftest emacsvox-agent-shell-initialization-gates-setting-announcements ()
  "Handshake completion does not announce startup defaults as user changes."
  (emacsvox-agent-shell-test--with-current-session
    (setf (alist-get :init-finished agent-shell--state) nil
          (alist-get :agent-config agent-shell--state)
          '((:default-config-options . (lambda () '(("effort" . "high"))))))
    (let ((option '((:id . "effort") (:name . "Effort") (:current-value . "low")))
          announcements)
      (cl-letf (((symbol-function 'emacsvox-agent-shell--notify-event)
                 (lambda (&rest args) (push args announcements))))
        (dolist (value '("low" "high"))
          (setf (alist-get :current-value option) value)
          (agent-shell--emit-event :event 'config-option-update
                                  :data (list (cons :config-options (list option)))))
        (should-not announcements)
        (setf (alist-get :init-finished agent-shell--state) t
              (alist-get :set-config-options agent-shell--state) t)
        (setf (alist-get :current-value option) "low")
        (agent-shell--emit-event :event 'config-option-update
                                :data (list (cons :config-options (list option))))
        (should (= 1 (length announcements)))))))

(ert-deftest emacsvox-agent-shell-rejects-unsupported-version ()
  "An older Agent Shell fails with an actionable version message."
  (let ((agent-shell--version "1.0.3"))
    (should (equal (should-error (emacsvox-agent-shell-enable) :type 'user-error)
                   '(user-error "Emacsvox requires Agent Shell 1.0.4 or newer")))))


(ert-deftest emacsvox-agent-shell-graphical-frame-processing-cues ()
  "A processing cue reaches the subscriber whose selected window qualifies."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-agent-shell-frames)
  (let* ((front (selected-frame)) (back (make-frame))
         (front-process (make-pipe-process :name "front speech" :noquery t))
         (back-process (make-pipe-process :name "back speech" :noquery t)))
    (unwind-protect
        (save-window-excursion
          (emacsvox-agent-shell-test--with-session-buffer
            (let ((shell (current-buffer)) destinations)
              (setq major-mode 'agent-shell-mode)
              (setq-local agent-shell--state (agent-shell--make-state :buffer shell)
                          emacsvox-agent-shell-speech-level 'auto)
              (set-window-buffer (frame-selected-window front) shell)
              (emacsvox-frame-speech-attach front front-process)
              (emacsvox-frame-speech-attach back back-process)
              (emacsvox-agent-shell-subscribe-frame shell front)
              (emacsvox-agent-shell-subscribe-frame shell back)
              (emacsvox-agent-shell--lifecycle-event-setup)
              (cl-letf (((symbol-function 'emacsvox-aural-submit-actions)
                         (lambda (&rest _) (push tts-speaker-process destinations))))
                (dolist (focused '(t nil))
                  (let ((emacsvox-agent-shell-foreground-speech-level (if focused 'full 'quiet))
                        (emacsvox-agent-shell-background-speech-level (if focused 'quiet 'full)))
                    (dolist (event '(init-started init-finished))
                      (setq destinations nil)
                      (agent-shell--emit-event :event event)
                      (should (equal destinations
                                     (list (if focused front-process back-process)))))))))))
      (emacsvox-frame-speech-detach front)
      (emacsvox-frame-speech-detach back)
      (delete-frame back)
      (delete-process front-process)
      (delete-process back-process))))

(ert-deftest emacsvox-agent-shell-graphical-shared-speaker-focus ()
  "A focused reply wins once per speaker regardless of subscription order."
  (skip-unless (display-graphic-p))
  (let* ((front (selected-frame)) (back (make-frame))
         (left (make-pipe-process :name "left speech" :noquery t))
         (right (make-pipe-process :name "right speech" :noquery t))
         (emacsvox-agent-shell-foreground-speech-level 'response)
         (emacsvox-agent-shell-background-speech-level 'notify)
         (emacsvox-agent-shell-signal-processing t))
    (unwind-protect
        (save-window-excursion
          (dolist (separate '(nil t))
            (when separate
              (emacsvox-frame-speech-attach front left)
              (emacsvox-frame-speech-attach back right))
            (dolist (order (list (list front back) (list back front)))
              (emacsvox-agent-shell-test--with-session-buffer
                (let ((shell (current-buffer)) replies notifications)
                  (setq major-mode 'agent-shell-mode)
                  (setq-local agent-shell--state (agent-shell--make-state :buffer shell)
                              emacsvox-agent-shell-speech-level 'auto
                              emacsvox-comint-autospeak t
                              agent-shell-section-functions '(emacsvox-agent-shell--record-response-section))
                  (set-window-buffer (frame-selected-window front) shell)
                  (set-window-buffer (frame-selected-window back) (get-buffer-create "*scratch*"))
                  (dolist (frame order) (emacsvox-agent-shell-subscribe-frame shell frame))
                  (emacsvox-agent-shell--lifecycle-event-setup)
                  (emacsvox-agent-shell--permission-event-setup)
                  (cl-letf (((symbol-function 'emacsvox-aural-submit)
                             (lambda (text &rest _) (push (cons (selected-frame) text) replies)))
                            ((symbol-function 'emacsvox-aural-submit-actions) #'ignore)
                            ((symbol-function 'tts-notify)
                             (lambda (text &rest _) (push (cons (selected-frame) text) notifications)))
                            ((symbol-function 'tts-stop) #'ignore)
                            ((symbol-function 'tts-notify-icon) #'ignore))
                    (agent-shell--emit-event :event 'input-submitted)
                    (emacsvox-agent-shell-test--render-response-section
                     :namespace-id "turn" :block-id "1-agent_message_chunk" :body "Answer")
                    (agent-shell--emit-event :event 'turn-complete :data '((:stop-reason . "end_turn")))
                    (should (equal replies (list (cons front "Answer"))))
                    (should (equal (mapcar #'car notifications) (and separate (list back))))
                    (setq replies nil notifications nil)
                    (agent-shell--emit-event
                     :event 'permission-request
                     :data '((:request-id . 42) (:tool-call-id . "run")
                             (:tool-call (:title . "Bash") (:raw-input (command . "echo alpha")))))
                    (should (equal (mapcar #'car replies) (list front)))
                    (should (string-match-p "echo alpha" (cdar replies)))
                    (should (equal (mapcar #'car notifications) (and separate (list back))))
                    (when separate
                      (should (string-match-p "Permission request" (cdar notifications)))
                      (should-not (string-match-p "echo alpha" (cdar notifications))))))))))
      (emacsvox-frame-speech-detach front)
      (emacsvox-frame-speech-detach back)
      (delete-frame back t)
      (delete-process left)
      (delete-process right))))

(ert-deftest emacsvox-agent-shell-graphical-pending-shared-speech ()
  "A pending update still reaches a subscriber sharing the desktop speaker."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-agent-shell-frames)
  (let ((first (selected-frame)) (second (make-frame)))
    (unwind-protect
        (save-window-excursion
          (emacsvox-agent-shell-test--with-current-session
            (let ((shell (current-buffer)) (emacsvox-agent-shell-speech-delay 60) spoken)
              (set-window-buffer (frame-selected-window first) shell)
              (set-window-buffer (frame-selected-window second) shell)
              (emacsvox-agent-shell-subscribe-frame shell first)
              (emacsvox-agent-shell-subscribe-frame shell second)
              (cl-letf (((symbol-function 'tts-notify-process) #'ignore)
                        ((symbol-function 'emacsvox-aural-submit)
                         (lambda (text &rest _) (push text spoken))))
                (dolist (body '("Both subscribed" "One remaining"))
                  (emacsvox-agent-shell-test--render-response-section
                   :namespace-id "out-of-turn" :block-id (concat body "-agent_message_chunk")
                   :body body :create-new t)
                  (when (equal body "One remaining")
                    (emacsvox-agent-shell-unsubscribe-frame shell second))
                  (cancel-timer emacsvox-agent-shell--out-of-turn-speech-timer)
                  (emacsvox-agent-shell--deliver-out-of-turn-pending shell)))
              (should (equal (nreverse spoken)
                             '("Agent update: Both subscribed" "Agent update: One remaining"))))))
      (delete-frame second))))

(ert-deftest emacsvox-agent-shell-pending-question-graphical-frames ()
  "Each frame jumps and speaks independently in a shared conversation."
  (skip-unless (display-graphic-p))
  (emacsvox-agent-shell-test--with-question
    (emacsvox-agent-shell-test--capture-events
      (agent-shell--on-request :state agent-shell--state
                              :acp-request (emacsvox-agent-shell-test--question-request)))
    (emacsvox-agent-shell--table-navigation-setup)
    (let ((shell (current-buffer)) (first (selected-frame)) (second (make-frame)))
      (unwind-protect
          (progn
            (set-window-buffer (frame-selected-window second) shell)
            (dolist (frame (list first second))
              (with-selected-frame frame
                (let ((peer (frame-selected-window (if (eq frame first) second first))) heard)
                  (goto-char (point-max))
                  (set-window-point peer (point-min))
                  (cl-letf (((symbol-function 'emacsvox-aural-submit)
                             (lambda (text &rest _) (push (cons (selected-frame) text) heard))))
                    (execute-kbd-macro (kbd "C-c q")))
                  (redisplay t)
                  (should (equal heard (list (cons frame "Choose a destination"))))
                  (should (get-text-property (point) 'agent-shell-elicitation-form-start))
                  (should (pos-visible-in-window-p (point)))
                  (should (= (window-point peer) (point-min)))))))
        (delete-frame second t)))))

(ert-deftest emacsvox-agent-shell-question-graphical-controls ()
  "Rendered question controls remain visible and operable in a real frame."
  (skip-unless (display-graphic-p))
  (emacsvox-agent-shell-test--with-question
    (emacsvox-agent-shell-test--capture-events
      (agent-shell--on-request :state agent-shell--state
                              :acp-request (emacsvox-agent-shell-test--question-request)))
    (redisplay t)
    (should (pos-visible-in-window-p (point)))
    (let* ((at-control (get-text-property (point) 'agent-shell-elicitation-control))
           (keys (if at-control "RET" "TAB RET")))
      (if (fboundp 'agent-shell-elicitation--keep-required-answered)
          (should (equal (map-elt at-control :value) "local"))
        (should (string-match-p "Choose a destination" (ems--this-line))))
      (let ((speech (emacsvox-agent-shell-test--question-speech
                     (emacsvox-agent-shell-test--capture-events
                       (execute-kbd-macro (kbd keys))))))
        (redisplay t)
        (should (pos-visible-in-window-p (point)))
        (should (seq-some (lambda (text) (string-match-p "Local, selected" text)) speech))
        (should (seq-some (lambda (text) (string-match-p "Keep files on this machine" text)) speech))))
    (agent-shell-elicitation--clear :state agent-shell--state)
    (emacsvox-agent-shell-test--question-goto 'select "destination" "local")
    (backward-char)
    (let ((speech (emacsvox-agent-shell-test--question-speech
                   (emacsvox-agent-shell-test--capture-events
                     (execute-kbd-macro (kbd "TAB"))))))
      (redisplay t)
      (should (pos-visible-in-window-p (point)))
      (should (= 1 (length speech)))
      (should (string-match-p "Destination.*Local.*expired" (car speech)))
      (should-not (string-match-p "Press Return" (car speech))))))

(ert-deftest emacsvox-agent-shell-inline-list-keys-respect-editing ()
  "Tab navigates a protected list and typed newlines continue an editable one."
  (require 'emacsvox-advice)
  (dolist (busy '(nil t))
    (emacsvox-agent-shell-test--with-explicit-input
      (let ((inhibit-read-only t))
        (goto-char (point-max))
        (insert "\n  - task"))
      (cl-letf (((symbol-function 'shell-maker-busy) (lambda () busy)))
        (dolist (key '("TAB" "<backtab>"))
          (goto-char (point-max))
          (let ((draft (buffer-string)))
            (should (assq 'speak (emacsvox-agent-shell-test--capture-events
                                   (execute-kbd-macro (kbd key)))))
            (should (equal draft (buffer-string)))))
        ;; The shell fixture builds the prompt without starting an ACP process.
        (add-hook 'post-self-insert-hook #'agent-shell--continue-list-item nil t)
        (emacsvox-agent-shell-test--capture-events (execute-kbd-macro (kbd "C-c i")))
        (goto-char (point-max))
        (dolist (step '(("TAB" "Bullet, indentation 4." "    - task")
                        ("<backtab>" "Bullet, indentation 2." "  - task")
                        ("C-j" "Bullet, indentation 2." "  - ")
                        ("C-j" "List ended." "")))
          (let ((events (emacsvox-agent-shell-test--capture-events
                          (execute-kbd-macro (kbd (car step))))))
            (should (equal (emacsvox-agent-shell-test--question-speech events)
                           (list (nth 1 step))))
            (should (equal (ems--this-line) (nth 2 step)))))
        (execute-kbd-macro "np")
        (should (string-suffix-p "np" (buffer-string)))
        (let ((kill-ring '("- pasted\n1. pasted")) (kill-ring-yank-pointer nil))
          (let ((events (emacsvox-agent-shell-test--capture-events
                          (execute-kbd-macro (kbd "C-y")))))
            (should (string-suffix-p "np- pasted\n1. pasted" (buffer-string)))
            (should-not (seq-some (lambda (text) (string-match-p "indentation\\|List ended" text))
                                  (emacsvox-agent-shell-test--question-speech events)))))))))

(ert-deftest emacsvox-agent-shell-copy-elements-keep-marks-after-rendering ()
  "Review copied code, quotations, cells and links after a real filter."
  (require 'emacsvox-test-speech)
  (let ((words "Apple Pears Muted Mask Fern Lime")
        (url "https://example.invalid/Plum"))
    (dolist (case '(code quote table link markdown))
      (save-window-excursion
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (setq major-mode 'agent-shell-mode)
          (use-local-map agent-shell-mode-map)
          (insert
           (pcase case
             ('code (concat "```sh\n" words "\n```\n"))
             ('quote (concat "> " words "\n> **Rose** and more\n"))
             ('table (concat "| Name | Fruit |\n|---|---|\n| Summer | " words " |\n"))
             ('link (format "[%s](%s)\n" words url))
             ('markdown (concat words " **Rose**\n"))))
          (agent-shell-markdown-replace-markup :complete t)
          (emacsvox-agent-shell-test--mark-words)
          (goto-char (point-min))
          (search-forward "Pears")
          (backward-char)
          (dolist (command
                   (pcase case
                     ('code (list 'emacsvox-agent-shell-copy-source-block
                                  (emacsvox-agent-shell--source-block-copy-command)
                                  'agent-shell-copy-dwim))
                     ('quote '(agent-shell-markdown-copy-blockquote-at-point agent-shell-copy-dwim))
                     ('table '(agent-shell-markdown-copy-table-cell-at-point agent-shell-copy-dwim))
                     ('link '(agent-shell-copy-link-url-at-point agent-shell-copy-dwim))
                     ('markdown '(agent-shell-copy-as-markdown))))
            (dolist (decline '(nil t))
              (let* ((emacsvox-speak-messages nil) (select-active-regions nil)
                     (transient-mark-mode t)
                     (kill-ring (list "Older")) (kill-ring-yank-pointer kill-ring)
                     (interprogram-cut-function nil) (interprogram-paste-function nil)
                     (calls 0)
                     (kill-transform-function
                      (lambda (text)
                        (cl-incf calls)
                        (unless decline (substring-no-properties text)))))
                (when (eq case 'markdown)
                  (goto-char (point-min))
                  (push-mark (point-max) t t))
                (let* ((out (emacsvox-test--command-output command)) (wire (car out)))
                  (should (= calls 1))
                  (should (= (length (cadr out)) 1))
                  (cond
                   (decline
                    (should (equal kill-ring '("Older")))
                    (should (string-search "Nothing copied" wire))
                    (should-not (string-search "yank-object" wire)))
                   ((eq case 'link)
                    (should (equal (car kill-ring) url))
                    (should (string-search "hidden password" wire))
                    (should-not (string-search "Plum" (prin1-to-string out))))
                   (t
                    (should (string-search words (car kill-ring)))
                    (when (memq case '(quote markdown))
                      (should (string-search "**Rose**" (car kill-ring))))
                    (let* ((review (emacsvox-test--command-output #'emacsvox-speak-current-kill))
                           (spoken (car review)))
                      (should (string-search "Apple" spoken))
                      (emacsvox-test--check-live-only review "Pears")
                      (should (string-search "hidden password" spoken))
                      (should-not (string-search "Mask" spoken))))))))))))))

(ert-deftest emacsvox-agent-shell-copy-region-and-element-feedback ()
  "Contextual copy confirms an element once and leaves region feedback intact."
  (require 'emacsvox-advice)
  (save-window-excursion
    (dolist (mode '(agent-shell-mode agent-shell-viewport-view-mode))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (setq major-mode mode)
        (use-local-map (symbol-value (intern (format "%s-map" mode))))
        (insert "[Docs](https://example.org)\n")
        (agent-shell-markdown-replace-markup :force t)
        (goto-char (point-min))
        (let ((kill-ring nil) (kill-ring-yank-pointer nil))
          (dolist (emacsvox-speak-messages '(nil t))
            (let* ((events (emacsvox-agent-shell-test--capture-events
                             (execute-kbd-macro (kbd "M-w"))))
                   (confirmation (list 'message "Link copied: https://example.org")))
              (should (equal (car kill-ring) "https://example.org"))
              (should (= 1 (cl-count confirmation events :test #'equal)))
              ;; Capturing 'message' records the echo that owns enabled speech.
              (should (equal (emacsvox-agent-shell-test--question-speech events)
                             (unless emacsvox-speak-messages (cdr confirmation))))))
          (push-mark (point) nil t)
          (forward-char 2)
          (let* ((transient-mark-mode t) (mark-active t) (emacsvox-speak-messages nil)
                 (events (emacsvox-agent-shell-test--capture-events
                           (execute-kbd-macro (kbd "M-w"))))
                 (speech (emacsvox-agent-shell-test--question-speech events)))
            (should (equal (car kill-ring) "Do"))
            (should (= (length speech) 1))
            (should (string-match-p "region.*copied" (car speech)))))))))

(ert-deftest emacsvox-agent-shell-copy-region-omits-source-buttons ()
  "Copy the language and literal code without the rendered copy buttons."
  (save-window-excursion
    (dolist (mode '(agent-shell-mode agent-shell-viewport-view-mode))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (setq major-mode mode)
        (use-local-map (symbol-value (intern (format "%s-map" mode))))
        (setq-local filter-buffer-substring-function #'agent-shell--filter-buffer-substring)
        (insert "```elisp\n(message \"⧉\")\n```\n```text\nexample\n```\n")
        (agent-shell-markdown-replace-markup :force t)
        (let ((kill-ring nil) (kill-ring-yank-pointer nil)
              (interprogram-cut-function nil) (interprogram-paste-function nil)
              (transient-mark-mode t))
          (goto-char (point-max))
          (push-mark (point) nil t)
          (goto-char (point-min))
          (emacsvox-agent-shell-test--capture-events
            (execute-kbd-macro (kbd "M-w")))
          (should (equal (split-string (car kill-ring) "\n" t)
                         '("elisp" "(message \"⧉\")" "text" "example")))
          (goto-char (point-min))
          (search-forward "elisp ⧉")
          (should (get-text-property (1- (point)) 'agent-shell-markdown-source-block-copy))
          (should (equal "" (filter-buffer-substring (1- (point)) (point)))))))))

(ert-deftest emacsvox-agent-shell-switch-buffer-speaks-destination ()
  "The picker announces an actual selection once and stays quiet on quit."
  (save-window-excursion
    (emacsvox-agent-shell-test--with-current-session
      (let ((shell (current-buffer)) (agent-shell-prefer-viewport-interaction nil))
        (map-put! agent-shell--state :agent-config '((:buffer-name . "Claude")))
        (setf (map-elt (map-elt agent-shell--state :session) :title) "Selected session")
        (switch-to-buffer "*scratch*")
        (cl-letf (((symbol-function 'agent-shell--read-shell-buffer)
                   (lambda (&rest _) (signal 'quit nil))))
          (should-not (emacsvox-agent-shell-test--question-speech
                       (emacsvox-agent-shell-test--capture-events
                         (condition-case nil (call-interactively #'agent-shell-switch-buffer)
                           (quit nil))))))
        (cl-letf (((symbol-function 'agent-shell--read-shell-buffer) (lambda (&rest _) shell)))
          (let ((speech (emacsvox-agent-shell-test--question-speech
                         (emacsvox-agent-shell-test--capture-events
                           (call-interactively #'agent-shell-switch-buffer)))))
            (should (eq shell (current-buffer)))
            (should (length= speech 1))
            (should (string-match-p "Selected session" (car speech)))))))))

(ert-deftest emacsvox-agent-shell-rename-confirms-actual-session ()
  "Confirm the marked shell and accepted title only after a successful rename."
  (dolist (result '(success failure expired))
    (emacsvox-agent-shell-test--with-current-session
      (let ((shell (current-buffer)) request)
        (map-put! agent-shell--state :base-buffer-name "Claude @ demo<2>")
        (map-put! agent-shell--state :supports-session-set-title t)
        (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "Proposed"))
                  ((symbol-function 'acp-send-request) (lambda (&rest args) (setq request args))))
          (should-not
           (emacsvox-agent-shell-test--question-speech
            (emacsvox-agent-shell-test--capture-events
              (if (fboundp 'agent-shell-buffer-list-rename)
                  (with-temp-buffer
                    (setq-local agent-shell-buffer-list--marked (list shell))
                    (call-interactively #'agent-shell-buffer-list-rename))
                (call-interactively #'agent-shell-rename-session))))))
        (should (equal (map-elt (plist-get request :request) :method) "session/set_title"))
        (when (eq result 'expired) (emacsvox-agent-shell--interaction-cleanup))
        (let ((speech (emacsvox-agent-shell-test--question-speech
                       (emacsvox-agent-shell-test--capture-events
                         (cl-letf (((symbol-function 'emacsvox-agent-shell--session-focused-p) #'ignore))
                           (if (eq result 'failure)
                               (funcall (plist-get request :on-failure) '((message . "Refused")) nil)
                             (funcall (plist-get request :on-success) '((title . "Accepted")))))))))
          (should (equal speech
                         (pcase result
                           ('success '("Claude @ demo<2>. Session renamed to Accepted."))
                           ('failure '("Claude @ demo<2>. Could not rename session. Refused"))
                           ('expired nil)))))))))

(when (fboundp 'agent-shell-list-buffers)
  (defun emacsvox-agent-shell-test--with-shell-list (title check)
    "Run CHECK with a live two-row session list and TITLE on the first shell."
    (save-window-excursion
      (let* ((agent-shell-buffer-list--buffer-name (generate-new-buffer-name " *test shells*"))
             (agent-shell-show-config-icons nil)
             (first (generate-new-buffer "Claude @ alpha"))
             (second (generate-new-buffer "Claude @ beta"))
             (shells (list first second)))
        (unwind-protect
            (cl-letf (((symbol-function 'agent-shell-buffers)
                       (lambda () (seq-filter #'buffer-live-p shells)))
                      ((symbol-function 'agent-shell-status) (lambda (&rest _) 'ready)))
              (dolist (shell shells)
                (with-current-buffer shell
                  (setq major-mode 'agent-shell-mode)
                  (setq-local shell-maker--config '((:name . "test"))
                              agent-shell--state
                              (agent-shell--make-state
                               :buffer shell :agent-config '((:buffer-name . "Claude")
                                                             (:identifier . claude))))
                  (setf (map-elt (map-elt agent-shell--state :session) :title)
                        (if (eq shell first) title "Second task"))))
              (funcall check first second))
          (when-let* ((buffer (get-buffer agent-shell-buffer-list--buffer-name)))
            (kill-buffer buffer))
          (mapc #'kill-buffer shells)))))

  (ert-deftest emacsvox-agent-shell-buffer-list-keeps-title-marks ()
    "Read printed marks on opening, row review and marking, even with an icon."
    (require 'emacsvox-test-speech)
    (dolist (source '(supplied printed))
      (let ((voice-lock-mode t)
            (words (emacsvox-agent-shell-test--marked-event-text)))
        (emacsvox-agent-shell-test--with-shell-list
         (if (eq source 'printed) (substring-no-properties words) words)
         (lambda (first second)
           (let ((agent-shell-show-config-icons (eq source 'printed)))
             (cl-letf (((symbol-function 'agent-shell--config-icon) (lambda (&rest _) "*")))
               (if (eq source 'supplied)
                   (emacsvox-agent-shell-test--check-response-marks #'agent-shell-list-buffers)
                 (call-interactively #'agent-shell-list-buffers)
                 (emacsvox-agent-shell-test--mark-words)))
             (setq-local voice-lock-mode t)
             (dolist (key '("." "m" "<up>"))
               (let ((wire (emacsvox-agent-shell-test--check-response-marks
                            (lambda () (interactive) (execute-kbd-macro (kbd key))))))
                 (should (string-search "alpha" wire))
                 (should (string-search "ready" wire))
                 (when (equal key "m")
                   (should (string-search "Marked" wire))
                   (should (eq (tabulated-list-get-id) second)))))
             (should (equal agent-shell-buffer-list--marked (list first)))))))))

  (ert-deftest emacsvox-agent-shell-buffer-list-refresh-follows-the-session ()
    "Protect the same shell through sorting and refresh, even with equal titles."
    (require 'emacsvox-test-speech)
    (let ((words "Apple Pears Muted Mask Fern Lime"))
      (emacsvox-agent-shell-test--with-shell-list
       words
       (lambda (first second)
         (with-current-buffer second
           (setf (map-elt (map-elt agent-shell--state :session) :title) words))
         (call-interactively #'agent-shell-list-buffers)
         (setq-local voice-lock-mode t)
         (save-restriction
           (narrow-to-region (line-beginning-position) (line-end-position))
           (emacsvox-agent-shell-test--mark-words))
         (setq tabulated-list-sort-key '("Name" . t))
         (let* ((out (emacsvox-test--command-output #'revert-buffer))
                (wire (car out)))
           (should (eq (tabulated-list-get-id) first))
           (should (= 2 (line-number-at-pos)))
           (emacsvox-test--check-live-only out "Pears")
           (should (string-search "hidden password" wire))
           (should (string-search "Fern" wire))
           (should-not (string-match-p "Mask\\|Muted" wire)))
         (call-interactively #'agent-shell-buffer-list-toggle-marks)
         (let ((read-row (lambda () (interactive) (execute-kbd-macro "."))))
           (should (string-search "hidden password" (car (emacsvox-test--command-output read-row))))
           (goto-char (point-min))
           (should (eq (tabulated-list-get-id) second))
           (should (string-search words (car (emacsvox-test--command-output read-row))))
           (with-current-buffer first
             (setf (map-elt (map-elt agent-shell--state :session) :title)
                   "Apple Pears Muted Mint Fern Lime"))
           (agent-shell-buffer-list--refresh)
           (goto-char (point-min))
           (forward-line)
           (should (string-search "Muted Mint" (car (emacsvox-test--command-output read-row)))))))))

  (ert-deftest emacsvox-agent-shell-buffer-list-protects-title-in-full-name ()
    "Check the title when it joins and leaves the full buffer name."
    (require 'emacsvox-test-speech)
    (let ((words "Apple Pears Muted Mask Fern Lime"))
      (emacsvox-agent-shell-test--with-shell-list
       words
       (lambda (first _second)
         (with-current-buffer first
           (map-put! agent-shell--state :base-buffer-name "Claude @ alpha")
           (rename-buffer (concat "Claude @ alpha: " words) t))
         (call-interactively #'agent-shell-list-buffers)
         (setq-local voice-lock-mode t)
         (emacsvox-agent-shell-test--mark-words)
         (dotimes (_ 2)
           (let* ((out (emacsvox-test--command-output #'agent-shell-buffer-list-toggle-full-names))
                  (wire (car out)))
             (emacsvox-test--check-live-only out "Pears")
             (should (string-search "hidden password" wire))
             (should-not (string-match-p "Mask\\|Muted" wire))
             (should (eq (tabulated-list-get-id) first))))))))

  (ert-deftest emacsvox-agent-shell-buffer-list-actions ()
    "Read the affected session and preserve native actions across refreshes."
    (save-window-excursion
      (let* ((agent-shell-buffer-list--buffer-name (generate-new-buffer-name " *shell list*"))
             (agent-shell-show-config-icons nil)
             (agent-shell-prefer-viewport-interaction nil)
             (first (generate-new-buffer "Claude @ alpha"))
             (second (generate-new-buffer "Claude @ beta"))
             (shells (list first second)))
        (unwind-protect
            (cl-letf (((symbol-function 'agent-shell-buffers)
                       (lambda () (seq-filter #'buffer-live-p shells)))
                      ((symbol-function 'agent-shell-status) (lambda (&rest _) 'ready)))
              (cl-mapc
               (lambda (shell title)
                 (with-current-buffer shell
                   (setq major-mode 'agent-shell-mode)
                   (setq-local shell-maker--config '((:name . "test")))
                   (setq-local agent-shell--state
                               (agent-shell--make-state
                                :buffer shell :agent-config '((:buffer-name . "Claude")
                                                              (:identifier . claude))))
                   (setf (map-elt (map-elt agent-shell--state :session) :title) title)))
               shells '("First task" "Second task"))
              (cl-flet ((press (key)
                          (emacsvox-agent-shell-test--question-speech
                           (emacsvox-agent-shell-test--capture-events
                             (execute-kbd-macro (kbd key))))))
                (should (equal (emacsvox-agent-shell-test--question-speech
                                (emacsvox-agent-shell-test--capture-events
                                  (call-interactively #'agent-shell-list-buffers)))
                               '("2 agent shells. alpha, First task, ready")))
                (should (equal (press "<down>") '("beta, Second task, ready")))
                (should (equal (press "<right>") '("ready")))
                (should (equal (press "<up>") '("ready")))
                (should (equal (press "<left>") '("alpha, First task, ready")))
                (let ((agent-shell-show-config-icons t))
                  (cl-letf (((symbol-function 'agent-shell--config-icon) (lambda (&rest _) "*")))
                    (should (equal (press "g") '("2 agent shells. alpha, First task, ready")))
                    (goto-char (point-min))
                    (should (equal (press ".") '("alpha, First task, ready")))))
                (press "g")
                (press "<down>")
                (should (equal (press "m") '("Marked beta, Second task, ready")))
                (should (eobp))
                (should (equal (press "<up>") '("Marked, beta, Second task, ready")))
                (should (equal (press ".") '("Marked, beta, Second task, ready")))
                (press "u")
                (should (equal (press "<up>") '("beta, Second task, ready")))
                (press "<up>")
                (should (equal (press "m") '("Marked alpha, First task, ready")))
                (should (eq second (tabulated-list-get-id)))
                (when (version<= "1.0.8" agent-shell--version)
                  (let (renamed)
                    (cl-letf (((symbol-function 'agent-shell-rename-session)
                               (lambda () (interactive) (setq renamed (current-buffer)))))
                      (press "R"))
                    (should (eq renamed first))))
                (should-not (emacsvox-agent-shell-test--question-speech
                             (emacsvox-agent-shell-test--capture-events
                               (agent-shell-buffer-list--refresh))))
                (should (eq second (tabulated-list-get-id)))
                (should (equal (press "<up>") '("Marked, alpha, First task, ready")))
                (should (equal (press "u") '("Unmarked alpha, First task, ready")))
                (should (equal (press "M") '("2 of 2 marked.")))
                (should (equal (press "t") '("0 of 2 marked.")))
                (should (equal (press "A") '("2 of 2 marked.")))
                (should (equal (press "U") '("0 of 2 marked.")))
                (should (equal (press "(") '("Full names. 2 agent shells. Claude @ beta, ready")))
                (should (equal (press ".") '("Claude @ beta, ready")))
                (should (equal (press "g") '("2 agent shells. Claude @ beta, ready")))
                (emacsvox-agent-shell-test--capture-events (emacsvox-table-reader-mode 1))
                (should (eq (key-binding "k") 'agent-shell-buffer-list-kill))
                (should (eq (key-binding "t") 'agent-shell-buffer-list-toggle-marks))
                (should (eq (key-binding (kbd "RET")) 'agent-shell-buffer-list-visit))
                (emacsvox-agent-shell-test--capture-events (emacsvox-table-reader-mode -1))
                (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
                  (should-not (press "k")))
                (should (buffer-live-p second))
                (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
                  (should (equal (press "k") '("Closed 1. 1 agent shell. Claude @ alpha, ready"))))
                (should-not (buffer-live-p second))
                (should (= 1 (length (press "RET"))))
                (should (eq first (current-buffer)))
                (switch-to-buffer agent-shell-buffer-list--buffer-name)
                (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
                  (should (equal (press "k") '("Closed 1. 0 agent shells."))))
                (should (equal (press "g") '("0 agent shells.")))))
          (when-let* ((list-buffer (get-buffer agent-shell-buffer-list--buffer-name)))
            (kill-buffer list-buffer))
          (mapc #'kill-buffer (seq-filter #'buffer-live-p shells)))))))

(when (fboundp 'agent-shell-quick-prompt-yank)
  (ert-deftest emacsvox-agent-shell-quick-prompt-yank ()
    "Quick Prompt's remapped yank speaks the inserted text once."
    (require 'emacsvox-advice)
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (use-local-map agent-shell-quick-prompt-map)
        (let ((kill-ring '("first" "second")) (kill-ring-yank-pointer nil)
              (current-prefix-arg nil) (prefix-arg nil) (last-prefix-arg nil)
              (interprogram-paste-function nil))
          (cl-letf (((symbol-function 'window-system) (lambda (&optional _) nil)))
            (should (equal (emacsvox-agent-shell-test--question-speech
                            (emacsvox-agent-shell-test--capture-events
                              (execute-kbd-macro (kbd "M-2 C-y"))))
                           '("second")))
            (should (equal (buffer-string) "second"))))))))

(ert-deftest emacsvox-agent-shell-copy-rendered-elements ()
  "M-w and contextual Return copy each element and speak one confirmation."
  (require 'emacsvox-advice)
  (save-window-excursion
    (dolist (case '(("| Name |\n|---|\n| Orbit |\n" "Orbit" "Orbit" "Table cell copied")
                    ("```elisp\n(+ 2 2)\n```\n" "(+ 2 2)" "(+ 2 2)" "Code block copied")
                    ("> Quoted text\n" "Quoted text" "Quoted text" "Blockquote copied")))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (setq major-mode 'agent-shell-mode)
        (use-local-map agent-shell-mode-map)
        (insert (nth 0 case))
        (agent-shell-markdown-replace-markup :complete t)
        (goto-char (point-min))
        (search-forward (nth 1 case))
        (backward-char)
        (let ((emacsvox-speak-messages nil) (kill-ring nil) (kill-ring-yank-pointer nil))
          (dolist (key (if (version<= "1.0.6" agent-shell--version)
                           '("M-w" "RET") '("M-w")))
            (setq kill-ring nil kill-ring-yank-pointer nil)
            (let ((events (emacsvox-agent-shell-test--capture-events (execute-kbd-macro (kbd key)))))
              (should (equal (current-kill 0) (nth 2 case)))
              (should (equal (emacsvox-agent-shell-test--question-speech events)
                             (list (nth 3 case)))))))))))

(ert-deftest emacsvox-agent-shell-titled-session-keeps-its-number ()
  "An automatically titled shell keeps its original session number in speech."
  (emacsvox-agent-shell-test--with-current-session
    (setf (map-elt agent-shell--state :base-buffer-name) "Claude @ sample<2>"
          (map-elt (map-elt agent-shell--state :agent-config) :buffer-name) "Claude")
    (cl-letf (((symbol-function 'agent-shell--project-name) (lambda () "sample")))
      (dolist (title '("Read logs" "Fix tests"))
        (setf (map-elt (map-elt agent-shell--state :session) :title) title)
        (rename-buffer (agent-shell-buffer-name-with-title "Claude" "sample") t)
        (let ((header (emacsvox-agent-shell--header-state)))
          (should (equal (emacsvox-agent-shell--format-brief-header header)
                         (format "Claude agent session 2, sample, %s." title)))
          (should (string-match-p (regexp-quote title)
                                  (emacsvox-agent-shell--format-full-header header))))))))

(ert-deftest emacsvox-agent-shell-question-initial-answer-and-description ()
  "Read the displayed question and respect required answers on both form layouts."
  (emacsvox-agent-shell-test--with-question
    (let* ((request (emacsvox-agent-shell-test--question-request))
           (fields (map-nested-elt request '(params requestedSchema properties)))
           (question "Which machine should receive the backup?"))
      (setf (map-elt fields 'destination)
            (cons (cons 'description question) (map-delete (map-elt fields 'destination) 'default)))
      (let ((speech (emacsvox-agent-shell-test--question-speech
                     (emacsvox-agent-shell-test--capture-events
                       (agent-shell--on-request :state agent-shell--state :acp-request request)))))
        (if (fboundp 'agent-shell-elicitation--keep-required-answered)
            (progn
              (should (seq-some (lambda (text)
                                  (and (string-match-p (regexp-quote question) text)
                                       (string-match-p "Local, selected.*An answer is required" text)))
                                speech))
              (should-error (execute-kbd-macro (kbd "RET")) :type 'user-error))
          (let* ((events (emacsvox-agent-shell-test--capture-events (execute-kbd-macro (kbd "TAB"))))
                 (choice (car (emacsvox-agent-shell-test--question-speech events))))
            (should (string-match-p (regexp-quote question) choice))
            (should (string-match-p "Local, unselected" choice))
            (emacsvox-agent-shell-test--capture-events (execute-kbd-macro (kbd "RET"))))))
      (should (equal "local" (map-nested-elt agent-shell--state
                                              '(:elicitations 123 :values "destination"))))
      ;; The inline preview's source block is a separate navigation stop.
      (let ((events (emacsvox-agent-shell-test--capture-events (execute-kbd-macro (kbd "TAB")))))
        (should (assq 'speak events))
        (should-not (get-text-property (point) 'agent-shell-elicitation-control)))
      (let ((speech (emacsvox-agent-shell-test--question-speech
                     (emacsvox-agent-shell-test--capture-events (execute-kbd-macro (kbd "TAB"))))))
        (should (string-match-p "Remote, unselected" (car speech)))))))

(ert-deftest emacsvox-agent-shell-question-other-answer-action ()
  "Clearing the Other checkbox preserves the selected radio answer."
  (emacsvox-agent-shell-test--with-question
    (let* ((request (emacsvox-agent-shell-test--question-request))
           (schema (map-nested-elt request '(params requestedSchema)))
           (custom `((type . "string") (title . "Other")
                     (_meta (,agent-shell-elicitation--custom-answer-meta-key
                             (questionId . "destination"))))))
      (push (cons 'destination_custom custom) (alist-get 'properties schema))
      (emacsvox-agent-shell-test--capture-events
        (agent-shell--on-request :state agent-shell--state :acp-request request))
      (emacsvox-agent-shell-test--question-goto 'custom)
      (cl-letf (((symbol-function 'agent-shell-elicitation--read-value)
                 (lambda (&rest _) "archive")))
        (let* ((events (emacsvox-agent-shell-test--capture-events
                         (execute-kbd-macro (kbd "RET"))))
               (speech (car (emacsvox-agent-shell-test--question-speech events))))
          (should (string-match-p "archive.*Return to clear" speech))
          (emacsvox-agent-shell-test--capture-events (execute-kbd-macro (kbd "RET")))
          (let ((values (map-nested-elt agent-shell--state '(:elicitations 123 :values))))
            (should-not (map-elt values "destination_custom"))
            (should (equal (map-elt values "destination") "remote"))))))))

(ert-deftest emacsvox-agent-shell-question-selected-optional-answer ()
  "Describe whether pressing Return on the selected radio clears or keeps it."
  (emacsvox-agent-shell-test--with-question
    (let* ((request (emacsvox-agent-shell-test--question-request))
           (schema (map-nested-elt request '(params requestedSchema)))
           (can-clear (fboundp 'agent-shell-elicitation--keep-required-answered)))
      (setf (map-elt schema 'required) [])
      (emacsvox-agent-shell-test--capture-events
        (agent-shell--on-request :state agent-shell--state :acp-request request))
      (emacsvox-agent-shell-test--question-goto 'select "destination" "remote")
      (let ((spoken (car (apply #'emacsvox-agent-shell--question-presentation
                                (emacsvox-agent-shell--question-at-point)))))
        (should (string-match-p (if can-clear "Remote, selected.*Return to clear"
                                  "Remote, selected.*Choose another option") spoken)))
      (let* ((events (emacsvox-agent-shell-test--capture-events (execute-kbd-macro (kbd "RET"))))
             (speech (emacsvox-agent-shell-test--question-speech events)))
        (should (= (length speech) 1))
        (should (string-match-p (if can-clear "Remote, unselected" "Remote, selected") (car speech)))
        (should (equal (map-nested-elt agent-shell--state '(:elicitations 123 :values "destination"))
                       (unless can-clear "remote")))))))

(ert-deftest emacsvox-agent-shell-document-preview-graphical-feedback ()
  "Bare and labelled previews speak one destination and open the original file."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (let* ((dir (make-temp-file "emacsvox-document-" t))
           (pdf (expand-file-name "sample.pdf" dir))
           (agent-shell-markdown-document-preview-handlers
            (list (list (cons :command (expand-file-name invocation-name invocation-directory))
                        '(:extensions "pdf")
                        (cons :save
                              (lambda (_file out)
                                (let ((coding-system-for-write 'no-conversion))
                                  (write-region
                                   (base64-decode-string
                                    "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAIAAACQd1PeAAAADElEQVR4nGP4//8/AAX+Av4N70a4AAAAAElFTkSuQmCC")
                                   nil out nil 'silent))
                                t))))))
      (unwind-protect
          (progn
            (write-region "%PDF-1.4" nil pdf nil 'silent)
            (dolist (markup (list pdf (format "![Budget](%s)" pdf)))
              (with-temp-buffer
                (switch-to-buffer (current-buffer))
                (setq major-mode 'agent-shell-mode)
                (use-local-map agent-shell-mode-map)
                (insert markup "\n")
                (agent-shell-markdown-replace-markup :force t :image-cache-directory dir)
                (goto-char (point-min))
                (should (get-text-property (point) 'agent-shell-markdown-image-document))
                (let* ((events (emacsvox-agent-shell-test--capture-events
                                 (emacsvox-agent-shell--semantic-item-feedback)))
                       (speech (car (emacsvox-agent-shell-test--question-speech events))))
                  (should (string-match-p "document preview" speech))
                  (should (= 2 (length (split-string speech (regexp-quote pdf)))))
                  (when (string-prefix-p "!" markup) (should (string-prefix-p "Budget" speech))))
                (let (opened)
                  (cl-letf (((symbol-function 'agent-shell-markdown-visit-file)
                             (lambda (&rest args) (setq opened (plist-get args :file)))))
                    (execute-kbd-macro (kbd "RET")))
                  (should (equal pdf opened))))))
        (delete-directory dir t)))))

(ert-deftest emacsvox-agent-shell-question-facts-compile ()
  "Question semantics survive the real aural validation and compilation path."
  (emacsvox-agent-shell-test--with-question
    (emacsvox-agent-shell-test--capture-events
      (agent-shell--on-request :state agent-shell--state
                              :acp-request (emacsvox-agent-shell-test--question-request)))
    (emacsvox-agent-shell-test--question-goto 'select "destination" "local")
    (pcase-let ((`(,text ,facts)
                 (apply #'emacsvox-agent-shell--question-presentation
                        (emacsvox-agent-shell--question-at-point))))
      (cl-letf (((symbol-function 'tts-speak) #'ignore))
        (let ((submission (emacsvox-aural-submit text :facts facts
                                               :module 'agent-shell :occasion 'navigation)))
          (should (emacsvox-aural-submission-plans submission)))))
    (agent-shell-elicitation--clear :state agent-shell--state)
    (pcase-let ((`(,text ,facts) (emacsvox-agent-shell--expired-question-presentation)))
      (cl-letf (((symbol-function 'tts-speak) #'ignore))
        (should (emacsvox-aural-submission-plans
                 (emacsvox-aural-submit text :facts facts
                                       :module 'agent-shell :occasion 'navigation)))))))

(ert-deftest emacsvox-agent-shell-queued-prompts-block-buffer-kill ()
  "Declining the upstream queue warning preserves the shell and queued text."
  (let ((buffer (generate-new-buffer " *queued-prompt-kill-test*")) prompt)
    (unwind-protect
        (with-current-buffer buffer
          (setq-local agent-shell--state '((:pending-prompts . ("Keep this request"))))
          (add-hook 'kill-buffer-query-functions
                    #'agent-shell--prompt-queue-confirm-kill-buffer nil t)
          (let ((noninteractive nil))
            (cl-letf (((symbol-function 'y-or-n-p)
                       (lambda (text) (setq prompt text) nil)))
              (should-not (kill-buffer buffer))))
          (should (buffer-live-p buffer))
          (should (equal prompt "1 prompt queued.  Kill anyway?"))
          (should (equal (map-elt agent-shell--state :pending-prompts) '("Keep this request"))))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer (setq kill-buffer-query-functions nil))
        (kill-buffer buffer)))))


(ert-deftest emacsvox-agent-shell-table-legacy-preferences-remain-scoped ()
  "Saved, local, ambiguous and late legacy choices survive until explicit inheritance."
  (let* ((symbol 'emacsvox-agent-shell-table-titles)
         (properties (copy-tree (symbol-plist symbol)))
         (old-default (default-value symbol))
         (emacsvox-table-reader--legacy-assigned nil)
         (emacsvox-table-reader--legacy-preexisting nil)
         (emacsvox-table-reader-titles '(row))
         (emacsvox-table-reader-mode-preferences nil))
    (unwind-protect
        (with-temp-buffer
          (setq major-mode 'agent-shell-mode)
          (set-default symbol '(column))
          (setq emacsvox-table-reader--legacy-assigned nil)
          (put symbol 'saved-value nil)
          (put symbol 'customized-value nil)
          (should (equal (emacsvox-table-reader--preference 'titles) '(row)))
          (put symbol 'saved-value '('(column)))
          (should (equal (emacsvox-table-reader--resolve 'titles) '(:value (column) :source legacy-mode)))
          (put symbol 'saved-value nil)
          (setq emacsvox-table-reader--legacy-preexisting (list symbol))
          (should (eq (plist-get (emacsvox-table-reader--resolve 'titles) :source) 'legacy-ambiguous))
          (setq emacsvox-table-reader--legacy-preexisting nil)
          (set-default symbol '(column))
          (should (eq (plist-get (emacsvox-table-reader--resolve 'titles) :source) 'legacy-mode))
          (setq emacsvox-table-reader-mode-preferences '((agent-shell-mode (titles . inherit))))
          (should (equal (emacsvox-table-reader--preference 'titles) '(row)))
          (set (make-local-variable symbol) nil)
          (should-not (emacsvox-table-reader--preference 'titles))
          (setq emacsvox-table-reader--buffer-preferences '((titles . inherit)))
          (should (equal (emacsvox-table-reader--preference 'titles) '(row)))
          (setq major-mode 'org-mode)
          (should (equal (emacsvox-table-reader--preference 'titles) '(row))))
      (set-default symbol old-default)
      (setplist symbol properties))))

(ert-deftest emacsvox-agent-shell-table-on-demand-quit-and-explicit-entry ()
  "On-demand policy keeps native keys until entry; quitting survives redraw invalidation."
  (dolist (mode '(agent-shell-mode agent-shell-viewport-view-mode))
    (emacsvox-agent-shell-test--with-rendered-table
        "Before\n| Name | Role |\n|---|---|\n| Alice | Engineer |\n| Bob | Writer |\nAfter\n"
      (setq major-mode mode)
      (use-local-map (symbol-value (intern (format "%s-map" mode))))
      (let ((emacsvox-table-reader-activation 'on-demand)
            (emacsvox-table-reader-movement-speech 'cell))
        (goto-char (point-min))
        (emacsvox-agent-shell--table-navigation-setup)
        (emacsvox-agent-shell--install-speech-control-bindings)
        (should-not (memq #'emacsvox-table-reader--before-command pre-command-hook))
        (should-not (memq #'emacsvox-table-reader--automatic-entry post-command-hook))
        (emacsvox-agent-shell--table-navigation-pre-command)
        (should-not emacsvox-table-reader--command-tick)
        (search-forward "Engineer") (backward-char (length "Engineer"))
        (emacsvox-agent-shell--table-navigation-post-command)
        (should-not emacsvox-agent-shell--table-navigation-active)
        (should-not (emacsvox-agent-shell--table-discovery-feedback (point-min) 'forward))
        (let ((events (emacsvox-agent-shell-test--capture-events
                        (call-interactively (key-binding (kbd "C-M-<down>"))))))
          (should emacsvox-agent-shell--table-navigation-active)
          (should (looking-at "Writer"))
          (should (string-prefix-p "Table reading. Writer" (cadr (assq 'speak events)))))
        (let ((origin (point)))
          (emacsvox-agent-shell-test--capture-events (call-interactively (key-binding "q")))
          (should (= (point) origin))
          (should-not emacsvox-table-reader--suspended)
          (should emacsvox-agent-shell--table-quit-tick)
          (let ((emacsvox-table-reader-activation 'automatic))
            ;; Temporary loss of the renderer's mapping must not release q.
            (cl-letf (((symbol-function 'emacsvox-agent-shell--table-readable-region) (lambda () nil)))
              (emacsvox-agent-shell--table-navigation-post-command))
            (emacsvox-agent-shell--table-navigation-post-command)
            (should-not emacsvox-agent-shell--table-navigation-active)
            (when (eq mode 'agent-shell-viewport-view-mode)
              (should (eq (key-binding "q") 'bury-buffer))))
          (emacsvox-agent-shell-test--capture-events (emacsvox-table-reader-mode 1))
          (should emacsvox-agent-shell--table-navigation-active)
          (emacsvox-agent-shell-test--capture-events (emacsvox-table-reader-mode -1))
          (should-not emacsvox-agent-shell--table-navigation-active)
          (emacsvox-agent-shell--table-navigation-pre-command)
          (goto-char (point-min))
          (emacsvox-agent-shell--table-navigation-post-command)
          (should-not emacsvox-agent-shell--table-quit-tick))
        (emacsvox-agent-shell--table-navigation-cleanup)))))

(ert-deftest emacsvox-agent-shell-table-graphical-line-entry-speaks-once ()
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (setq major-mode 'agent-shell-mode)
      (use-local-map agent-shell-mode-map)
      (setq-local agent-shell--state '((:agent-config . ((:mode-line-name . "Codex")))))
      (setq-local emacsvox-aural-source-transform-function #'emacsvox-agent-shell--prepare-speech-text)
      (insert (agent-shell-markdown-convert
               "Before\n\n| Name | Notes |\n|---|---|\n| Alice | Long |\n| Bob | Short |\n\nAfter\n"))
      (visual-line-mode 1)
      (goto-char (point-min))
      (emacsvox-agent-shell--table-navigation-setup)
      (redisplay t)
      (let (spoken)
        (cl-letf (((symbol-function 'tts-speak)
                   (lambda (text &rest _) (push (string-trim (substring-no-properties text)) spoken)))
                  ((symbol-function 'emacsvox-icon) #'ignore))
          (while (and (not emacsvox-agent-shell--table-navigation-active) (not (eobp)))
            (setq spoken nil)
            (execute-kbd-macro (kbd "<down>")))
          (should (equal spoken '("Table, 2 data rows, 2 columns. Name.")))
          (setq spoken nil)
          (execute-kbd-macro (kbd "<down>"))
          (should (equal spoken '("Alice, Name. Long, Notes.")))
          (execute-kbd-macro "q")
          (setq spoken nil)
          (should (eq (key-binding (kbd "<up>")) 'previous-line))
          (while (and (> (point) (point-min))
                      (not (seq-some (lambda (text) (string-match-p "Name.*Notes" text)) spoken)))
            (execute-kbd-macro (kbd "<up>"))
            (should-not emacsvox-agent-shell--table-navigation-active))
          (should (seq-some (lambda (text) (string-match-p "Name.*Notes" text)) spoken))
          (should-not (seq-some (lambda (text) (string-match-p "Table," text)) spoken)))))))

(ert-deftest emacsvox-agent-shell-table-reuses-one-complete-rendering ()
  (emacsvox-agent-shell-test--with-rendered-table
      "| Name | Role |\n|---|---|\n| Alice | Engineer |\n| Bob | Writer |\n"
    (setq major-mode 'agent-shell-mode)
    (goto-char (point-min))
    (search-forward "Name")
    (let ((build (symbol-function 'emacsvox-agent-shell--index-table)) (calls 0))
      (cl-letf (((symbol-function 'emacsvox-agent-shell--index-table)
                 (lambda (&rest args) (cl-incf calls) (apply build args))))
        (emacsvox-agent-shell-test--capture-presentations
          (emacsvox-agent-shell--table-navigation-setup)
          (emacsvox-agent-shell-table-next-row)
          (emacsvox-agent-shell-table-next-column)
          (emacsvox-agent-shell--table-navigation-post-command)
          (emacsvox-agent-shell-table-copy-cell)
          (should (equal (car kill-ring) "Engineer")))
        (should (= calls 1))
        (let* ((cell (emacsvox-agent-shell--table-snapshot))
               (start (car (plist-get cell :positions))))
          (save-restriction
            (narrow-to-region (point) (point-max))
            (should-not (emacsvox-agent-shell--table-snapshot)))
          (should (emacsvox-agent-shell--table-snapshot))
          (let ((hidden (make-overlay (point) (1+ (point)))))
            (overlay-put hidden 'invisible t)
            (should-not (emacsvox-agent-shell--table-snapshot))
            (delete-overlay hidden))
          (with-silent-modifications
            (remove-text-properties start (1+ start) '(agent-shell-markdown-table-cell-start nil)))
          (should-not (emacsvox-agent-shell--table-readable-region))
          (should-not (emacsvox-agent-shell--table-snapshot))
          (should (= calls 4)))))))

(ert-deftest emacsvox-agent-shell-table-quit-permits-a-direct-jump-to-another-table ()
  (emacsvox-agent-shell-test--with-rendered-table
      "| Name | Age |\n|---|---|\n| Alice | 40 |\n\nBetween\n\n| Name | Age |\n|---|---|\n| Bob | 50 |\n"
    (setq major-mode 'agent-shell-mode)
    (goto-char (point-min))
    (search-forward "Alice")
    (let ((emacsvox-table-reader-activation 'automatic))
      (emacsvox-agent-shell--table-navigation-setup)
      (emacsvox-agent-shell-test--capture-presentations
        (emacsvox-agent-shell--table-leave)
        (search-forward "40")
        (emacsvox-agent-shell--table-navigation-post-command)
        (should-not emacsvox-agent-shell--table-navigation-active)
        (search-forward "Bob")
        (emacsvox-agent-shell--table-navigation-post-command)
        (should emacsvox-agent-shell--table-navigation-active)
        (should (equal "Bob" (plist-get (emacsvox-agent-shell--table-snapshot) :data)))))))

(ert-deftest emacsvox-agent-shell-suspended-table-motion-skips-logical-parsing ()
  "Moving after a deliberate quit stays cheap until navigation reaches prose."
  (dolist (mode '(agent-shell-mode agent-shell-viewport-view-mode))
    (emacsvox-agent-shell-test--with-rendered-table
        "Before\n| Name | Role |\n|---|---|\n| Alice | Engineer |\n| Bob | Writer |\nAfter\n"
      (setq major-mode mode)
      (let ((emacsvox-table-reader-activation 'automatic))
        (goto-char (point-min))
        (search-forward "Engineer")
        (emacsvox-agent-shell--table-navigation-setup)
        (should emacsvox-agent-shell--table-navigation-active)
        (emacsvox-agent-shell-test--capture-events (emacsvox-table-reader-mode -1))
        (let ((original (buffer-string)))
          (cl-letf (((symbol-function 'emacsvox-agent-shell--table-snapshot)
                     (lambda () (ert-fail "Parsed a deliberately suspended table"))))
            (dotimes (_ 3)
              (emacsvox-agent-shell--table-navigation-pre-command)
              (goto-char (point-min))
              (search-forward "Writer")
              (should (get-text-property (point) 'agent-shell-markdown-table-source))
              (emacsvox-agent-shell--table-navigation-post-command)
              (should emacsvox-agent-shell--table-quit-tick)
              (should-not emacsvox-agent-shell--table-navigation-active)))
          (should (equal original (buffer-string))))
        (emacsvox-agent-shell--table-navigation-pre-command)
        (goto-char (point-min))
        (emacsvox-agent-shell--table-navigation-post-command)
        (should-not emacsvox-agent-shell--table-quit-tick)))))

(ert-deftest emacsvox-agent-shell-end-of-buffer-omits-bottom-notification ()
  "M-> reads the live prompt once without a competing bottom notification."
  (require 'emacsvox-advice)
  (dolist (draft '("" "keep this draft"))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (emacsvox-agent-shell-test--insert-live-chat-input draft)
        (let ((original (buffer-string)))
          (goto-char (point-min))
          (dotimes (_ 2)
            (let ((events (emacsvox-agent-shell-test--capture-events
                            (execute-kbd-macro (kbd "M->")))))
              (should (= (point) (point-max)))
              (should (member '(icon large-movement) events))
              (should-not (assq 'notify events))
              (should (equal (mapcar #'cadr
                                    (seq-filter (lambda (event) (eq (car event) 'speak))
                                                events))
                             (list (concat "Codex> " draft))))))
          (should (equal (buffer-string) original)))))))

(ert-deftest emacsvox-agent-shell-buffer-boundary-notification-scope ()
  "Top, intermediate positions and ordinary buffers keep position feedback."
  (require 'emacsvox-advice)
  (dolist (case '((fundamental-mode end-of-buffer nil "bottom")
                  (agent-shell-mode beginning-of-buffer nil "top")
                  (agent-shell-mode end-of-buffer 5 "%")))
    (pcase-let ((`(,mode ,command ,argument ,expected) case))
      (with-temp-buffer
        (insert (apply #'concat (make-list 100 "row\n")))
        (setq major-mode mode)
        (let ((events
               (cl-letf (((symbol-function 'emacsvox-speak-line) #'ignore))
                 (emacsvox-agent-shell-test--capture-events
                   (funcall-interactively command argument)))))
          (should (= (length (seq-filter (lambda (event) (eq (car event) 'notify))
                                        events))
                     1))
          (should (string-match-p (regexp-quote expected)
                                  (cadr (assq 'notify events)))))))))

(ert-deftest emacsvox-agent-shell-live-input-graphical-kill-owns-one-edit ()
  "Speak the exact removal once and never confirm a read-only copy as an edit."
  (require 'emacsvox-advice)
  (skip-unless (display-graphic-p))
  (dolist (kind '(edit two-lines copy failure))
    (ert-info ((symbol-name kind))
      (emacsvox-agent-shell-test--with-explicit-input
        (visual-line-mode 1)
        (emacsvox-agent-shell-test--capture-events (emacsvox-agent-shell-edit-input))
        (goto-char (+ 6 (agent-shell--prompt-input-start)))
        (redisplay t)
        (let ((command (key-binding (kbd "C-k")))
              (current-prefix-arg (and (eq kind 'two-lines) 2))
              (buffer-read-only (memq kind '(copy failure)))
              (kill-read-only-ok (eq kind 'copy))
              (size (buffer-size)) (last-command nil)
              (kill-ring nil) (interprogram-cut-function nil) (interprogram-paste-function nil)
              (emacsvox-use-icons nil) (emacsvox-speak-messages nil)
              reports)
          (should (eq command 'kill-visual-line))
          (cl-letf (((symbol-function 'tts--speak)
                     (lambda (text)
                       (push (list (substring-no-properties text)
                                   (plist-get emacsvox-aural-submission-context :module)
                                   emacsvox-aural-submission-occasion
                                   (plist-get emacsvox-aural-submission-facts :edit-operation))
                             reports))))
            (if (eq kind 'failure)
                (should-error (call-interactively command) :type 'buffer-read-only)
              (call-interactively command)))
          (should (equal (car kill-ring) (if (eq kind 'two-lines) "line\nsecond line" "line")))
          (if buffer-read-only
              (progn (should (= size (buffer-size))) (should-not reports))
            (should (= (- size (buffer-size)) (length (car kill-ring))))
            (should (equal reports (list (list (car kill-ring) 'agent-shell 'edit 'deletion))))))))))

(ert-deftest emacsvox-agent-shell-motion-line-diagnostics-respect-masks-and-prefix ()
  "Latency logs must not capture a raw line before speech selects its range."
  (require 'emacsvox-advice)
  (emacsvox-agent-shell--install-advice)
  (let* ((tts-speaker-process (make-pipe-process :name "line-diagnostics" :noquery t))
         (tts-notify-process tts-speaker-process) (tts-quiet nil) (tts-program "log-null")
         (emacsvox-use-icons nil) (emacsvox-speak-messages nil))
    (unwind-protect
        (dolist (mode '(agent-shell-mode fundamental-mode))
          (with-temp-buffer
            (setq major-mode mode)
            (insert "OutsideRange ")
            (let ((start (point)))
              (insert "Public " (propertize "PrivatePassword" 'emacsvox-aural--password-source t)
                      " FoldedValue end")
              (overlay-put (make-overlay (- (point) 15) (- (point) 4)) 'invisible t)
              (goto-char start))
            (let ((current-prefix-arg '(4)) (this-command 'emacsvox-speak-line)
                  (emacsvox-aural-presentation-history nil)
                  (emacsvox-aural-diagnostic-log-file (make-temp-file "line-audit"))
                  packets diagnostics)
              (unwind-protect
                  (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                            ((symbol-function 'tts--protocol-queue-text)
                             (lambda (text &rest _) (push text packets))))
                    (call-interactively this-command)
                    (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
                    (setq diagnostics (with-temp-buffer
                                        (insert-file-contents emacsvox-aural-diagnostic-log-file)
                                        (buffer-string)))
                    (when (eq mode 'agent-shell-mode)
                      (should (string-search "line-presentation-start" diagnostics)))
                    (should (string-search "submission-start" diagnostics))
                    (should emacsvox-aural-presentation-history)
                    (dolist (data (list packets emacsvox-aural-presentation-history diagnostics))
                      (let ((output (format "%S" data)))
                        (should (string-search "Public" output))
                        (if (eq data packets)
                            (should (string-search "PrivatePassword" output))
                          (should (string-search "hidden password" output))
                          (should-not (string-search "PrivatePassword" output)))
                        (dolist (hidden '("OutsideRange" "FoldedValue"))
                          (should-not (string-search hidden output))))))
                (delete-file emacsvox-aural-diagnostic-log-file)))))
      (delete-process tts-speaker-process))))

(ert-deftest emacsvox-agent-shell-motion-other-modes-keep-nontext-prompt ()
  "Installing Agent Shell must leave the core line confirmation in other modes."
  (require 'emacsvox-advice)
  (emacsvox-agent-shell--install-advice)
  (let ((emacsvox-agent-shell-line-speech-max-characters 5)
        (emacsvox-speak-messages nil)
        (emacsvox-use-icons nil))
    (with-temp-buffer
      (insert "Some\x01 text")
      (goto-char 1)
      (setq-local ems--speak-max-length 4)
      (let (question presentations)
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (prompt) (setq question prompt) nil))
                  ((symbol-function 'emacsvox-aural-submit)
                   (lambda (content &rest _) (push content presentations))))
          (call-interactively #'emacsvox-speak-line))
        (should question)
        (should (string-match-p "nontext" question))
        (should-not presentations)))))

(provide 'emacsvox-agent-shell-tests)
;;; emacsvox-agent-shell-tests.el ends here
