(asdf:defsystem #:surge24
  :name "Surge 2.4"
  :author "Michael Elhadad"
  :license "MIT"
  :description "The SURGE Generation Grammar for English - FUF Platform for Natural Language Generation / Syntactic Realization."
  :depends-on (#:fuf54)
  :serial t
  :components (
	       (:file "tpat")
	       (:file "types")
	       (:file "focusing")
	       (:file "cleft")
	       (:file "topic")
	       (:file "inversion")
	       (:file "correlation")
	       (:file "raising")
	       (:file "passive")
	       (:file "parenthetical")
	       (:file "transitivity")
	       (:file "voice")
	       (:file "adverbial")
	       (:file "mood")
	       (:file "clause")
	       (:file "verb-group")
	       (:file "np")
	       (:file "complex")
	       (:file "determiner")
	       (:file "gr-modular")
	       (:file "special")
	       (:file "nba")))

