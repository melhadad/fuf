;;; -*- Mode:Lisp; Syntax:Common-Lisp; Package: -*-
;;; -----------------------------------------------------------------------
;;; File:         complex.lisp
;;; Description:  Grammatical systems for complex constituents
;;; Author:       Michael Elhadad & Jacques Robin
;;; Created:      19 Dec 1991
;;; Modified:     19 Aug 1992: plural for conjunctions of > 2 elements.
;;;               ?? Feb 1993: JR added adverbials attached to clause complex
;;;                5 Jul 1995: SURGE 2.2 VERSION
;;;                            - Added generic-mood constraint on clause
;;;                              conjunction.
;;;                            - Added alt complex-populate-common
;;;                              and complex of ordinal and cardinal
;;;                              explanations on how to add conjoinable cats.
;;;                            - Added punctuation choice of others than comma
;;;               12 Oct 1997: - Added alt mood in complex clause.
;;;               28 Dec 2026: SURGE 2.4 VERSION
;;;                            - A comma after the second part of an apposition
;;;                              too; none in a restrictive apposition of 3
;;;                            - Ruth and Peter's car with (joint yes)
;;;                            - Conjoined clauses as subject or object: who
;;;                              has the mood and the binder (conjunction-mood)
;;;                            - After SURGE 2.3 (Charles Callaway): pre-conj (both,
;;;                              either, neither); relaters; complex adv
;;;                            - Ellipsis: decided at the end, at every level and
;;;                              for any number of clauses; not if a tense, a
;;;                              polarity or a modality would be lost
;;;                            - Number, person and gender of conjunctions and
;;;                              appositions (complex-number), also for pronouns:
;;;                              Ruth and I opened our letter (index-agreement)
;;;                            - The mood of conjoined questions
;;;               29 Dec 2026: - The adverbials of a conjunction of clauses are not
;;;                              lost: Tomorrow, take the hammer and hit the nail.
;;;                            - Only the letter and the book (focusing-adverb)
;;;                            - A conjunction of clauses has no tag, cleft, topic or
;;;                              inversion of its own
;;;               30 Dec 2026: Does Ruth have to open the letter and close the door?
;;;                            The letter was looked at by Ruth and the door by Peter
;;;                            Interjection, response and addressee of a conjunction of
;;;                            clauses: Alas, Ruth slept and Peter left.
;;;                            An adverb in the middle of a conjunction of clauses is
;;;                            refused; it was left out (nothing-inside)
;;;                            Ruth and Peter, who are tired, slept: a qualifier of
;;;                            the whole (modifiers-of-all); the other modifiers are
;;;                            refused, they were left out
;;;                            The more Ruth sleeps, the happier she is: two members,
;;;                            see correlation.lisp
;;;                            raising is in the members, not in the whole
;;;                            focusing-adverb without a category: only Ruth and Peter
;;; -----------------------------------------------------------------------
;;; FUF - a functional unification-based text generation system. (Ver. 5.4)
;;;
;;; Copyright (c) 1987-2027 by Michael Elhadad.
;;;
;;; Released under the MIT License. See the file LICENSE.
;;; -----------------------------------------------------------------------

;; Complex constituents are syntactic complexes - either conjunction or
;; apposition. The type is specified as (complex T).
;; All conjuncts in a complex must be of the same cat.
;; All existing cats can be part of a complex (cf Winograd AppB).
;; The length of a complex in not limited by syntax (but obviously it
;; is by psychological factors).
;; The main features in a complex are:
;; common: all the features that MUST be common to all conjuncts.
;; distinct: the list of constituents in car/cdr form (~ macro is useful).
;; For appositions: restrictive yes/no
;; For conjunctions: conjunction (a conj).
;; NOTE: this is the generic handler for complex constructs, when no
;; more than just checking that common is indeed common and putting
;; commas and conjunctions is involved.
;; For handling cat specific phenomena (in particular ellipsis), a
;; special branch must be added for complex-clause etc...

;; Enforce a common cat for all elements of the list
;; Do NOT DO  (common ((cat {^ ^ cat}))) alone.
;; because this will fail on a conj proper + common
;; To avoid that: first thought of some hack...
;; Solution would involve defining a configuration like:
;; Instead, map from top-level cat to lowest level category for each top
;; which is a specialization of all.
;; Example:    NP
;;            /  \
;;        common proper
;;           \    /
;;          BOTTOM-NP
;; But then, you loose the information specific to each constituent
;; (common becomes bottom-np) and when you recurse on it, it will
;; do the wrong thing (lost info. that was common).  To avoid that
;; you would need to manually copy existing cats of constituents to
;; another feature (NOT through conflation)
;; something like (alt (((cat common) (np-type common)) ...))
;; and then do (cat {^ ^ common cat}) in the constituent.
;; This is really ugly... and really destroys the consistency of
;; the typing scheme (that is, you can loose information through
;; unification instead of always gaining some).
;; Instead, here is what I do here:
;; If a cat is given in a constituent, use it.
;; otherwise inherit it from common.
;; NOTE: this does not enforce the constraint of common cat for all
;; conjoints as the hack would do.
;; SO: how do you enforce the constraint?
;; SOLUTION (credit to Frank Smadja): you must realize that the
;; categories NP, AP, PP, CLAUSE have something special - they are
;; the real generic grammatical categories.  All specializations
;; are just defined for implementation reasons.  The constraint on
;; conjunction is that the generic cats are the same - not the
;; specializations.  So let's define a new feature called
;; generic-cat which will be added by each branch of the grammar.
;; And each time, we match the generic cats of all conjoints together.

;; 21 Dec 93: Same solution for the issue of mood in conjoined clauses.
;; The mood system has evolved so that "mood" now means much more than just
;; declarative or interrogative (with subtypes such as possessive-relative
;; etc).  So use a feature generic-mood to keep only the specific info
;; affecting constraints on conjunction.  [Far from trivial to determine
;; the legal combinations of moods in conjunctions.]

;; NOTE: If you want to allow for conjunctions of a new cat xx, you need to:
;; 1/ Add xx under complex in types.l
;;    (define-feature-type complex (clause verb-group np ap pp np-head adj...))
;; 2/ Add a declaration in types.l
;;    (define-feature-type xx (simple-xx complex-xx))
;; 3/ In gr-modular.l in the alt for all cats, do:
;;    ((cat simple-xx)
;;     (complex none) ...)
;; 4/ Add xx under alt complex-populate-common
;; 5/ Add xx under alt constituent-cat

(in-package "FUG5")

(def-conj complex
  (cat #(under complex))
  (distinct given)    ;; fail if nothing specified
  (focusing-adverb #(external adverb-by-default))
  (alt conj-type (:index complex)
      (((complex conjunction)
	(conjunction ((cat conj)))
	;; Before the first conjunct: both Ruth and Peter, either Ruth or Peter  (after SURGE 2.3)
	(alt pre-conj (:index pre-conj)
	  (((pre-conj none))
	   ((pre-conj given)
	    (pre-conj ((cat conj)))))))
       ((complex apposition)
	(restrictive ((alt (no yes)))))
       ;; The more Ruth sleeps, the happier she is.   See correlation.lisp
       ((complex comparative-correlation)
	(alt members-can-correlate
	  (((control (members-can-correlate path))
	    (conjunction none))
	   ;; Fail without trying more: see define-bk-class in gr-modular.lisp
	   ((control (not (members-can-correlate path)))
	    (correlation-refused yes)
	    (correlation-refused none)))))))

  ;; Note: we assume this cat is instantiated (use #(under complex)).
  (common ((cat {^ ^ cat})))

  ;; Pass required features into common for specific cats
  ;; Check this alt together with constituent-cat below
  (alt complex-populate-common (:index cat)
    (((cat clause)
      (control (legal-places path))
      ;; Words in the middle are said in one of the conjuncts: Ruth slept and Peter, however, left.
      (control (nothing-inside path))
      (:& no-focusing)
      ;; A tag is in the last conjunct, a cleft or a topic in any of them
      (cleft none)
      (topic none)
      (raising none)
      (control (member #@{^ inversion} '(nil none no)))
      (control (not (conjunction-inverts path)))
      (tag ((alt (none no))))
      (:! conjunction-mood)
      (common ((generic-mood {^2 generic-mood})
	       (scope {^2 scope})
	       (restrictive {^2 restrictive})))
      ;; The more Ruth sleeps and the less she eats, the happier she is.
      (alt common-correlated
	(((control (eq #@{^ complex} 'comparative-correlation))
	  (common ((correlated yes))))
	 ((control (and (not (eq #@{^ complex} 'comparative-correlation)) (has-correlation path)))
	  (verbal-ellipsis no)
	  (subject-ellipsis no)
	  (common ((correlated yes))))
	 ((control (not (or (eq #@{^ complex} 'comparative-correlation) (has-correlation path)))))))
      (alt common-mood
        (;; Peter tried to open the letter and to read it.
	 ;; Did Ruth open the letter and did Peter close the door?
	 ((mood ((alt common-mood-given (#(under non-finite) #(under interrogative)))))
	  (common ((mood {^2 mood}))))
	 ;; ME Added 17 Jul 95
	 ((common ((mood {^ generic-mood})))))))
     ((cat np)
      (:& index-agreement)
      (:! modifiers-of-all)
      ;; Ruth's and Peter's cars, but with (joint yes): Ruth and Peter's car
      (alt joint-possessor
        (((joint #(under yes))
	  (syntax ((case #(under possessive))))
	  (common ((syntax ((case objective)))))
	  (punctuation ((append-after "'s"))))
	 ((common ((syntax ((case {^3 syntax case})))))))))
     ((cat verb-group))
     ((cat adv)
      (:! no-modifiers-of-all))
     ((cat ap)
      (:! no-modifiers-of-all))
     ((cat ordinal))
     ;; ten to 15 dollars
     ((cat cardinal)
      (number plural))
     ((cat pp)
      (:! no-modifiers-of-all))
     ((cat np-head)
      (:! no-modifiers-of-all))
     ((cat partitive)
      (:& index-agreement)
      (:! modifiers-of-all))
     ((cat adj))))

  ;; Recurse through elements of list
  (:! list)

  ;; For complex clauses, handle global adverbials
  ;; (If they cannot be said the clause fails: an opt around it all left them out without a word.)
  (alt complex-clause-adverbial (:index cat)
    (((cat #(under clause))
      (:! old-circum)
      ;; However, Ruth slept and Peter left.  (after SURGE 2.3)
      (:& relaters)
      ;; Peter, take the hammer and hit the nail.
      (:! clause-frame)
      (:! predicate-modifiers)
      (:! circumstantials)
      ;; 12 Oct 97: ME & YD Removed old alt on mood -- put full mood here.
      ;; This fixes the bug:
      ;; "Near is the hour [when] bears bite people and dogs bite cats."
      ;; "when" did not appear because the mood of bound was never traversed.
      ;; Only the conjuncts have a mood: Tomorrow, take the hammer and hit the nail.
      (opt mood-of-conjunction ((:! mood)))
      ;; 12 Aug 14 (ME) Share all clause pattern treatment with clause
      (:& clause-pattern))
     ((control (not (subsume 'clause #@{^ cat})))))))


;; QUALIFIER of a conjunction or an apposition of noun phrases, as in one noun phrase (see qualifier in np.lisp):
;; Ruth and Peter, who are tired, slept.     The king and the queen of England slept.
;; Ruth or Peter, who is tired, slept.       Ruth, my sister, who is tired, slept.
;; It is behind the last member.  The pronoun and the verb of a relative clause agree with the whole, as the verb of
;; the clause does.  It is who if all members are persons.
;; Other modifiers of the whole are refused (see words-lost in types.lisp): they would not be said.
(def-alt modifiers-of-all
  (((control (and (not (words-lost path)) (not #@{^ qualifier}))))
   ((control (and (not (words-lost path)) #@{^ qualifier}))
    ;; Ruth and Peter's sister, with (joint yes), but not: Ruth's and Peter's of England sister
    (control (or (not (subsume 'possessive #@{^ syntax case})) (eq #@{^ joint} 'yes)))
    (semantics ((qualifier {^2 qualifier})))
    (alt persons
      (((control (and (not #@{^ animate}) (only-persons (leads-to '{^} path))))
	(animate yes))
       ((control (or #@{^ animate} (not (only-persons (leads-to '{^} path))))))))
    ;; After names a clause does not restrict, if nothing else is given: see basic-proper in np.lisp
    (alt names
      (((control (and (not #@{^ qualifier restrictive}) (subsume 'clause #@{^ qualifier cat})
		      (only-names (leads-to '{^} path))))
	(qualifier ((restrictive no))))
       ((control (or #@{^ qualifier restrictive} (not (subsume 'clause #@{^ qualifier cat}))
		     (not (only-names (leads-to '{^} path))))))))
    (:! qualifier-before-s)
    (semantics ((:& qualifier-itself))))
   ;; Fail without trying more: see define-bk-class in gr-modular.lisp
   ((control (words-lost path))
    (modifier-refused yes)
    (modifier-refused none))))

;; For the other categories: very tired and happy is (modifier ((lex "very"))) in the first member.
(def-alt no-modifiers-of-all
  (((control (not (words-lost path))))
   ((control (words-lost path))
    (modifier-refused yes)
    (modifier-refused none))))


;; The mood of a conjunction of clauses, and who has the binder:
;; Peter knows that Ruth opened the letter and that Bo read it.   (mood bound-nominal) in the conjuncts
;; Peter knows that Ruth opened the letter and Bo read it.        (mood bound-nominal) in the conjunction
;; If a conjunction that is a subject, object or complement has no mood, it follows from the first conjunct.
;; If this has none either, see open-mood in clause.lisp.
;; The mood of a question is also that of the conjunction, which ends in a question mark:
;; What did Ruth open and did Peter close the door?
(def-alt conjunction-mood
  (((distinct ((car ((mood #(under bound-nominal))))))
    (alt conjunction-binder
      (((control (not #@{^ mood}))
	(mood declarative))
       ((mood #(under bound-nominal))
	(binder ((gap yes))))
       ((control (and #@{^ mood} (not (subsume 'bound-nominal #@{^ mood}))))))))
   ((distinct ((car ((mood #(under interrogative))))))
    (alt question-mood
      (((control (not #@{^ mood}))
	(mood {^ distinct car mood}))
       ((control #@{^ mood})))))
   ((control (and (not (subsume 'bound-nominal #@{^ distinct car mood}))
		  (not (subsume 'interrogative #@{^ distinct car mood}))
		  (or #@{^ mood} (not (member #@{^ synt-funct} '(subject object subj-comp)))))))
   ((control (and (not (subsume 'bound-nominal #@{^ distinct car mood}))
		  (not (subsume 'interrogative #@{^ distinct car mood}))
		  (not #@{^ mood}) (member #@{^ synt-funct} '(subject object subj-comp))))
    (alt conjuncts-mood
      (((distinct ((car ((mood given)))))
	(mood {^ distinct car mood}))
       ((control (not #@{^ distinct car mood}))
	(distinct ((car ((controlled given)))))
	(mood infinitive))
       ((control (not (or #@{^ distinct car mood} #@{^ distinct car controlled})))
	(mood bound-nominal)))))))


;; DERIVE THE FEATURES OF COMPLEX CONSTITUENT FROM CONJUNCTS *****
;; Here only done for number, person and gender (see complex-number).
(def-alt list
  (:demo "How many conjuncts are there: 0, 1, 2, or more?")
  (((distinct ((car none)))                 ;; the list is empty
    (cset ()))                              ;; do not recurse on anything
   ((distinct ((cdr ((car none)))))         ;; the list has only 1 elt
    (number {^ constituent number})
    (person {^ constituent person})
    (constituent ((cat ((alt (given {^ ^ common cat}))))))
    (constituent ((generic-cat {^ ^ common cat})))
    (constituent ((:! constituent-cat)))
    (constituent {^ distinct car})
    (pattern (focusing-adverb constituent qualifier focusing-after))
    (cset ((= constituent qualifier focusing-adverb focusing-after) (- common))))

   ((distinct ((cdr ((cdr ((car none))))))) ;; list has only 2 elts
    (opt ((conjunction ((cat conj) (lex "and"))))) ;; default
    (constituent1 {^ distinct car})
    (constituent2 {^ distinct cdr car})
    ;; hack to avoid the common/proper problem
    (constituent1 ((cat ((alt (given {^ ^ common cat}))))))
    (constituent2 ((cat ((alt (given {^ ^ common cat}))))))
    (alt generic-cats
      (((control (not (eq #@{^ complex} 'comparative-correlation)))
	(constituent1 ((generic-cat {^ ^ common cat})))
	(constituent2 ((generic-cat {^ ^ common cat}))))
       ;; The sooner Ruth leaves, the better.
       ((control (eq #@{^ complex} 'comparative-correlation)))))
    (constituent1 ((:! constituent-cat)))
    (constituent2 ((:! constituent-cat)))
    (:! complex-number)
    (alt complex-type (:index complex)
      (((complex conjunction)
	(constituent1 ((punctuation ((after ((alt (given none))))))))
	(pattern (dots start focusing-adverb pre-conj constituent1 conjunction constituent2
                       qualifier focusing-after stop-kernel dots)))
       ((complex apposition)
	(alt apposition-restrictive
	    (((restrictive no)
	      ;; Ruth, my sister, opened the letter.
	      (constituent1 ((punctuation ((after ",")))))
	      (constituent2 ((punctuation ((after ((alt (given ",")))))))))
	     ((restrictive yes)
	      (constituent1 ((punctuation ((after none))))))
	     ((constituent1 ((punctuation ((after given))))))))
	(pattern (dots start focusing-adverb constituent1 constituent2 qualifier focusing-after stop-kernel dots)))
       ((complex comparative-correlation)
	(constituent1 ((punctuation ((after ((alt (given ","))))))))
	;; The of a member that is not a clause: The more, the better.
	(alt the-of-the-first
	  (((control (short-member (leads-to '{^ constituent1} path)))
	    (first-the ((cat phrase) (lex "the"))))
	   ((control (not (short-member (leads-to '{^ constituent1} path)))))))
	(alt the-of-the-second
	  (((control (short-member (leads-to '{^ constituent2} path)))
	    (second-the ((cat phrase) (lex "the"))))
	   ((control (not (short-member (leads-to '{^ constituent2} path)))))))
	(pattern (dots start first-the constituent1 second-the constituent2 stop-kernel dots)))))
    (cset ((+ constituent1 constituent2) (- common start stop-kernel)))

    ;; Add a special treatment for clauses
    ;; Would do similar for other cases of ellipsis *****
    (:! clause-ellipsis))

   ((distinct ((cdr ((cdr ((car given))))))) ;; list w/more than 3 elts
    (constituent {^ distinct car})
    (constituent ((cat ((alt (given {^ ^ common cat}))))))
    (constituent ((:! constituent-cat)))
    ;; No commas in a restrictive apposition: my friend the doctor Peter
    (alt list-comma
      (((complex apposition)
	(restrictive #(under yes))
	(constituent ((punctuation ((after ((alt (given none)))))))))
       ((constituent ((punctuation ((after ((alt (given ",")))))))))))
    (rest ((cat {^ ^ cat})
	   (complex {^ ^ complex})
	   (common {^ ^ common})
	   (restrictive {^ ^ restrictive})
	   (conjunction {^ ^ conjunction})
	   (distinct {^ ^ distinct cdr})))
    (:! complex-number)
    (rest ((verbal-ellipsis {^ ^ verbal-ellipsis})
	   (subject-ellipsis {^ ^ subject-ellipsis})))
    (:! clause-ellipsis)
    (pattern (dots start focusing-adverb pre-conj constituent rest qualifier focusing-after stop-kernel dots))
    (cset ((+ constituent rest) (- common start stop-kernel))))))


;; NUMBER, PERSON AND GENDER of a complex noun phrase, for the verb and for pronouns (index-agreement).
;; If the input gives the number, this one is used:
;; Bread and butter is good.                (number singular)
;; The function deciding-conjunct in types.lisp has examples of the other cases.
(def-alt complex-number
  (((control (eq (deciding-conjunct '{^} path) 'all))
    (number plural)
    (alt joint-person
      (;; Ruth and I opened our letter.
       ((control (eq (joint-person '{^} path) 'first)) (person first))
       ((control (eq (joint-person '{^} path) 'second)) (person second))
       ((control (not (joint-person '{^} path)))))))
   ;; Ruth, my sister, opened her letter.
   ((control (eq (deciding-conjunct '{^} path) 'first))
    (number {^ distinct car number})
    (person {^ distinct car person})
    (gender {^ distinct car gender})
    (animate {^ distinct car animate}))
   ;; Ruth or Peter opened his letter.
   ((control (eq (deciding-conjunct '{^} path) 'last))
    (alt last-conjunct
      (((control #@{^ rest})
	(number {^ rest number})
	(person {^ rest person})
	(gender {^ rest gender})
	(animate {^ rest animate}))
       ((control (not #@{^ rest}))
	(number {^ constituent2 number})
	(person {^ constituent2 person})
	(gender {^ constituent2 gender})
	(animate {^ constituent2 animate})))))
   ((control (eq (deciding-conjunct '{^} path) 'none)))))


;; ELLIPSIS in conjoined clauses
;; Ruth opened the letter and Peter the door.               (verbal-ellipsis yes)
;; Ruth opened the letter and closed the door.              (subject-ellipsis yes)
;; Ruth opened the letter and the door.                     both
;; Ruth opened the letter, closed the door and slept.       In a list of clauses: all or none.
;; Ruth opened the letter and Peter did not open the door.  No ellipsis: another polarity.
;; The functions same-verb and same-subject in types.lisp say when.  To have everything said:
;; (verbal-ellipsis no), (subject-ellipsis no).
(def-conj ellipsis
  ;; Nothing has the feature end-of-unification: these alts wait until all the rest is finished.
  (alt verb-ellipsis (:wait end-of-unification)
    (((control (every-conjunct 'same-verb '{^} path))
      (verbal-ellipsis yes)
      (distinct ((cdr ((car ((process ((gap yes)))
			     (particle ((gap yes)))
			     (preposition-after-verb ((gap yes)))
			     (fronted-aux ((gap yes))))))))))
     ((verbal-ellipsis no))))

  (alt subject-ellipsis (:wait end-of-unification)
    (((control (every-conjunct 'same-subject '{^} path))
      (subject-ellipsis yes)
      (distinct ((cdr ((car ((synt-roles ((subject ((gap yes)))))
			     (fronted-aux ((gap yes)))))))))
      ;; Does Ruth have to open the letter and close the door?
      (alt modal-ellipsis
	(((control (every-conjunct 'same-modal-rest '{^} path))
	  (distinct ((cdr ((car ((process ((modal-rest ((gap yes))))))))))))
	 ((control (not (every-conjunct 'same-modal-rest '{^} path)))))))
     ((subject-ellipsis no)))))

(def-alt clause-ellipsis
  (((control (and (subsume 'clause #@{^ cat}) (eq #@{^ complex} 'conjunction)))
    (:& ellipsis))
   ((control (not (and (subsume 'clause #@{^ cat}) (eq #@{^ complex} 'conjunction)))))))


;; Check this alt together with populate-common above
(def-alt constituent-cat (:index cat)
  ;; Possible cats of a constituent in a list/complex
  ;; And what features must be in common for each.
  (((cat clause)
    (generic-mood {^2 common generic-mood}) ;; all conjuncts have same mood.
    (alt constituent-mood
         (:demo "Is constituent mood specified or inherited from complex?")
         (((mood #(under mood)))
          ((mood {^2 common mood}))))
    (restrictive {^2 common restrictive})
    ;; The more Ruth sleeps, the happier she is: see correlation.lisp
    (alt constituent-correlated
      (((control (eq #@{^2 common correlated} 'yes))
	(correlated yes))
       ((control (not (eq #@{^2 common correlated} 'yes)))))))
   ((cat np)
    (syntax ((case {^3 common syntax case}))))
   ;; CANNOT HAVE JUST ((cat complex)) to catch all other cats, because
   ;; this would also work for clause and nps and remove the constraint...
   ((cat verb-group))
   ((cat #(under list)))
   ((cat adv))
   ((cat ap))
   ((cat pp))
   ((cat np-head))
   ((cat partitive))
   ((cat cardinal))
   ((cat ordinal))
   ((cat adj))))


;; ============================================================
(provide "complex")
;; ============================================================
