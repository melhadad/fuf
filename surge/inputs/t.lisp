;;; -*- Mode:Lisp; Syntax:Common-Lisp; Package: FUG5 -*-
;;; -----------------------------------------------------------------------
;;; File:         t.lisp
;;; Description:  A few more examples
;;; Author:       Michael Elhadad
;;; Created:      15 Dec 1996
;;; Modified:     31 Dec 2026 be-deleted-1 without be-deleted-relative
;;; Package:      FUG5
;;; -----------------------------------------------------------------------

(in-package "FUG5")

(def-test c100
  "Resist with obstination."
  ((cat clause)
   (mood imperative)
   (process ((type material) (effective no) (lex "resist")))
   (partic ((agent ((cat personal-pronoun) (person second)))))
   (pred-modif
    ((manner ((cat pp)
	      (np ((cat common) (lex "obstination") (countable no)))))))))


(def-test c101
  "How do you resist?"
  ((cat clause)
   (mood wh)
   (scope {^ pred-modif manner})
   (process ((type material) (effective no) (lex "resist")))
   (partic ((agent ((cat personal-pronoun) (person second)))))))


(def-test c102
  "By what is TPR controlled?"
  ((cat clause)
   (mood wh)
   (scope {^ partic agent})
   (proc ((type material)
	  (voice passive)
	  ;; (agentless no)
	  (lex "control")))
   (partic ((affected ((cat np) (head === "TPR") (countable no)))))))


(def-test c103
  "How's TPR controlled?"
  ((cat clause)
   (mood wh)
   (scope {^ pred-modif manner})
   (process ((type material)
	     (voice passive)
	     (lex "control")))
   (partic ((affected ((cat np) (head === "TPR") (countable no)))))))

;; Three clauses joined after a noun.  Ignored: the sentence is right, but takes about 14,000
;; backtracking points, and *test-limit* is 2,000.
#+ignore(def-test be-deleted-1
  "The man crushed by love, now knowing what love is and happy about it."
  ((cat common)
   (lex "man")
   (animate yes)
   (definite yes)
   (qualifier ((cat clause)
	       (complex conjunction)
	       (distinct ~(((cat clause)
			    (mood past-participle)
			    (proc ((type material) (lex "crush") (voice passive)))
			    (controlled {^ partic affected})
			    (partic ((agent ((cat common) (lex "love") (countable no) (definite no)))
				     (affected ((animate yes))))))
			   ((cat clause)
			    (mood present-participle)
			    (proc ((type mental) (lex "know")))
			    (controlled {^ partic processor})
			    (adverb ((lex "now")))
			    (partic ((phenomenon ((cat clause)
						  (mood wh-nominal)
						  (scope {^ partic attribute})
						  (proc ((type ascriptive)))
						  (partic ((carrier ((cat common) (lex "love") (countable no) (definite no)))
							   (attribute ((cat common) (animate no))))))))))
			   ((cat clause)
			    (mood verbless)
			    (proc ((type ascriptive)))
			    (controlled {^ partic carrier})
			    (partic ((carrier ((animate yes)))
				     (attribute ((cat ap)
						 (lex "happy")
						 (qualifier ((cat pp)
							     (prep ((lex "about")))
							     (np ((cat personal-pronoun)
								  (gender neuter))))))))))))))))
