;; Emacsvox compatibility-bridge baseline, updated for named palette voices.
;; Captured with Emacs 31 from test/scenarios/emacsvox-core-scenarios.el.
((:name forward-char :events ((stop nil) (letter "l")) :value nil
	:state
	(:text "alpha beta\n" :point 2 :mark nil :mark-active nil
	       :modified nil :kill-ring nil))
 (:name backward-char :events ((stop nil) (letter "a")) :value nil
	:state
	(:text "alpha beta\n" :point 1 :mark nil :mark-active nil
	       :modified nil :kill-ring nil))
 (:name next-line :events ((stop nil) (speak (:text "second"))) :value
	nil :state
	(:text "first\nsecond\n" :point 7 :mark nil :mark-active nil
	       :modified nil :kill-ring nil))
 (:name previous-line :events ((stop nil) (speak (:text "first")))
	:value nil :state
	(:text "first\nsecond\n" :point 1 :mark nil :mark-active nil
	       :modified nil :kill-ring nil))
 (:name beginning-of-buffer :events
	((message "Mark set") (icon large-movement) (stop nil)
	 (speak (:text "first"))
	 (notify (:text " top " :personalities ((0 5 voice-monotone-extra))) nil))
	:value nil :state
	(:text "first\nsecond\n" :point 1 :mark 9 :mark-active t
	       :modified nil :kill-ring nil))
 (:name end-of-buffer :events
	((message "Mark set") (icon large-movement) (stop nil)
	 (tone 130.8 150 force)
	 (notify (:text " bottom " :personalities ((0 8 voice-monotone-extra)))
		 nil))
	:value nil :state
	(:text "first\nsecond\n" :point 14 :mark 1 :mark-active t
	       :modified nil :kill-ring nil))
 (:name delete-forward-char :events ((tone 500 75 force) (letter "a"))
	:value nil :state
	(:text "bc" :point 1 :mark nil :mark-active nil :modified t
	       :kill-ring nil))
 (:name kill-word :events
	((tone 500 75 force) (speak (:text "alpha"))) :value nil
	:state
	(:text " beta" :point 1 :mark nil :mark-active nil :modified t
	       :kill-ring ("alpha")))
 (:name kill-ring-save :events
	((stop nil) (icon mark-object)
	 (message "region containing 1 lines copied to kill ring ")
         (stop nil)
         (speak (:text "region containing 1 lines copied to kill ring ")))
	:value nil :state
	(:text "alpha beta" :point 1 :mark 6 :mark-active t :modified
	       nil :kill-ring ("alpha")))
 (:name newline :events ((tone 225 75 force)) :value nil :state
	(:text "alpha\n beta" :point 7 :mark nil :mark-active nil
	       :modified t :kill-ring nil))
 (:name beginning-of-visual-line :events nil :value 1 :state
	(:text "alpha beta\n" :point 1 :mark nil :mark-active nil
	       :modified nil :kill-ring nil))
 (:name next-logical-line :events
	((stop nil) (speak (:text "second"))) :value nil :state
	(:text "first\nsecond\n" :point 7 :mark nil :mark-active nil
	       :modified nil :kill-ring nil))
 (:name forward-word :events ((speak (:text "beta"))) :value t :state
	(:text "alpha beta" :point 7 :mark nil :mark-active nil
	       :modified nil :kill-ring nil))
 (:name backward-word :events ((speak (:text "beta"))) :value t :state
	(:text "alpha beta" :point 7 :mark nil :mark-active nil
	       :modified nil :kill-ring nil))
 (:name back-to-indentation :events
	((stop nil) (speak (:text "  alpha"))) :value nil :state
	(:text "  alpha\n" :point 3 :mark nil :mark-active nil
	       :modified nil :kill-ring nil))
 (:name forward-sentence :events ((stop nil) (speak (:text "Second sentence.")))
	:value 16 :state
	(:text "First sentence.  Second sentence.  Third sentence."
	       :point 16 :mark nil :mark-active nil :modified nil
	       :kill-ring nil))
 (:name forward-paragraph :events
	((stop nil) (icon paragraph) (speak (:text "\nSecond paragraph.\n")))
	:value 0 :state
	(:text
	 "First paragraph.\n\nSecond paragraph.\n\nThird paragraph.\n"
	 :point 18 :mark nil :mark-active nil :modified nil :kill-ring
	 nil))
 (:name forward-list :events
	((icon large-movement) (stop nil)
	 (speak (:text "(one) (two)")))
	:value 6 :state
	(:text "(one) (two)" :point 6 :mark nil :mark-active nil
	       :modified nil :kill-ring nil))
 (:name forward-page :events
	((stop nil) (icon scroll) (speak (:text "second page\n\f"))) :value nil
	:state
	(:text "first page\n\fsecond page\n\fthird page\n" :point 13
	       :mark 26 :mark-active t :modified nil :kill-ring nil))
 (:name forward-sexp :events
	((stop nil) (icon large-movement) (speak (:text "(one)"))) :value nil
	:state
	(:text "(one) (two)" :point 6 :mark nil :mark-active nil
	       :modified nil :kill-ring nil))
 (:name insert-char :events ((speak (:text "latin small letter x")))
	:value nil :state
	(:text "axb" :point 3 :mark nil :mark-active nil :modified t
	       :kill-ring nil))
 (:name delete-backward-char :events
	((tone 500 75 force) (letter "a")) :value nil :state
	(:text "bc" :point 1 :mark nil :mark-active nil :modified t
	       :kill-ring nil))
 (:name backward-kill-word :events
	((tone 500 75 force) (speak (:text "beta"))) :value nil :state
	(:text "alpha " :point 7 :mark nil :mark-active nil :modified
	       t :kill-ring ("beta")))
 (:name kill-line :events
	((stop nil) (icon delete-object) (tone 500 75 force)
	 (speak (:text "alpha\n")))
	:value nil :state
	(:text "beta\n" :point 1 :mark nil :mark-active nil :modified
	       t :kill-ring ("alpha\n")))
 (:name upcase-word :events
	((tone 800 100 force) (speak (:text "beta"))) :value nil
	:state
	(:text "ALPHA beta gamma" :point 6 :mark nil :mark-active nil
	       :modified t :kill-ring nil))
 (:name downcase-word :events
	((tone 600 100 force) (speak (:text "BETA"))) :value nil
	:state
	(:text "alpha BETA GAMMA" :point 6 :mark nil :mark-active nil
	       :modified t :kill-ring nil))
 (:name capitalize-word :events
	((tone 800 100 force) (speak (:text "beta"))) :value nil
	:state
	(:text "Alpha beta gamma" :point 6 :mark nil :mark-active nil
	       :modified t :kill-ring nil)))
