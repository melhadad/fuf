;;; -*- Mode:Lisp; Syntax:Common-Lisp; Package:  -*-
;;; -----------------------------------------------------------------------
;;; File:         mood.lisp
;;; Description:  New mood system for SURGE
;;; Author:       Michael Elhadad & Jacques Robin
;;; Created:      27 Nov 1992
;;; Modified:      5 Jul 1995 SURGE 2.2 VERSION
;;;                  - Add generic-mood to deal with same-mood constraint
;;;                    in clause conjunction
;;;                  - Allow innermost-role to be none (no partic).
;;;                  - Allow binders for non-finite except imperative
;;;                  - Add possessive-relative "The man whose car I wash"
;;;                5 Nov 1995 - Fix rule of which/that/who for relative-marker
;;;               12 May 1995 - Fix alt infinitive for bare-infinitive...
;;;                             Fix alt subject-mood for bare-infinitive...
;;;               19 Aug 1996 - Remove (dative-move no) to (mood relative)
;;;                             to allow relative clauses of lexical
;;;                             processes of 3 roles.
;;;               28 Dec 2026 SURGE 2.4 VERSION
;;;                  - Her opening the letter (possessive-determiner)
;;;                  - Questions inside a clause: wh-nominal (in SURGE 2.3
;;;                    wh with question-mode indirect), wh-ever-nominal
;;;                  - After SURGE 2.3 (Charles Callaway): how + adjective or
;;;                    adverb, binders of any category
;;;                  - Added displaced (question, relative) in the constituent
;;;                    that the clause starts with
;;;                  - Without whom did Ruth sleep?  The garden where Ruth
;;;                    slept.  The man that your father is.
;;;                  - A question keeps the preposition: On whom did she depend?
;;;                  - Who opened it?  For: Ruth and Peter (person-inside)
;;;               29 Dec 2026
;;;                  - Who never opened it?  The adverb is not fronted
;;;                  - Which letter did Ruth open?  In whose garden did she
;;;                    sleep?  How many of them did she open?  The question is
;;;                    the constituent under scope (see displaced-itself)
;;;                  - Whichever letter: ever is given to the scope at once
;;;                    (see ever-in-scope)
;;;                  - A question or relative pronoun has the index and the
;;;                    syntax of its scope, not its modifiers or partitive:
;;;                    Who opened the letter?, for some of the nurses
;;;                    (see syntax-of-scoper)
;;;                  - The nurses, one of whom slept.  The letter, the author
;;;                    of which slept.  The phrase with the relative pronoun is
;;;                    in front as a whole (see relative-itself)
;;;                  - Ruth knows which letter to open, how to open it
;;;                    (wh-infinitive)
;;;                  - The places of focusing adverbs in the pattern of a pp
;;;                  - Tag questions: Ruth slept, didn't she?
;;;                  - Was it Ruth who opened the letter?  No verb is fronted
;;;                    in the clause itself (see cleft.lisp)
;;;               30 Dec 2026 What, however, did Ruth open? (after-question)
;;;                  - The letter wants to be looked at: controlled can lead to
;;;                    the prepositional phrase (see passive.lisp)
;;;                  - How very tired is Ruth is refused (how-refused)
;;; -----------------------------------------------------------------------

(in-package "FUG5")

;; The tensed verb before the subject: in questions, and with inversion in statements (see inversion.lisp)
(def-conj auxiliary-in-front
  (cset ((- fronted-aux)))
  (alt aux (:wait {^ verb tensed-feature})
    (((fronted-aux
       ((person {^2 verb tensed-feature person})
	(number {^2 verb tensed-feature number})
	(ending {^2 verb tensed-feature ending})
	(tense  {^2 verb tensed-feature tense })
	(auxiliary {^2 verb tensed-feature auxiliary})
	(cat    {^2 verb tensed-feature cat})
	(lex    {^2 verb tensed-feature lex})))))))

(def-alt mood
  ;; MOOD SYSTEM
  ;; For relative and interrogative, the mapping scope to role is
  ;; delayed after the transitivity system (same time as the voice
  ;; system does the mapping semantic/syntactic roles).
  ;; In this first system, all pre-selections that can be derived from
  ;; the mood are set.
  (:index mood)
  (:demo "Deciding between mood finite and non-finite")

  (((mood finite)
    (alt finite (:index mood)
      (:demo
       "Is the clause declarative, interrogative, relative or subordinate?")
      (((mood declarative)
	(generic-mood declarative)
	(pattern ({^ headers 1} {^ headers 2} stop-header dots start dots)))

       ;; Was it Ruth who opened the letter?  The question is in cleft-clause.
       ((mood yes-no)
	(control (has-cleft path))
	(generic-mood interrogative))

       ((mood #(under interrogative))
	(control (not (and (has-cleft path) (eq #@{^ mood} 'yes-no))))
	(generic-mood interrogative)
	;; for both yes-no and wh questions, front the tensed part
	;; of the verb group and the not particle.
	;; copy everything from tensed-feature except the gap
	;; (therefore cannot just conflate them).
	;; Note: these are all the features known to the morphology.
	(scope ((gap yes)))
	(alt wh-or-yes-no
	  (((mood wh))
	   ((mood yes-no))))
	(process ((interrogative {^2 mood})))
	(:& auxiliary-in-front))

       ;; wh-nominal: an embedded question.  Like wh, it has a scope and a question in front, but there is
       ;; no inversion.  It can be used where any bound-nominal can.
       ;; I know what love is.  What they did next was surprising.  Peter helps whoever sleeps.
       ;; (SURGE 2.3: wh with question-mode indirect)
       ((mood #(under wh-nominal))
	(generic-mood declarative)
	(scope ((gap yes)))
	(:! ever-in-scope))

       ((mood #(under bound))
	;; For conjunctions like:
	;; I know who he is and whether he is coming.
	(generic-mood declarative)
	(pattern (stop-header dots binder dots start dots))
	;; Any other category must be given: He left the day she arrived.  (SURGE 2.3)
	(binder ((cat ((alt (given conj))))))
	(alt bound-moods (:index mood)
	  (((mood bound-nominal)
	    (binder ((lex ((alt binder-lex (given "that" "whether" "if"))))))
	    ;; If clause is scoped by a long distance dependency, don't use
	    ;; binder: the person who you think [that] won the prize.
	    (alt bound-scoped (:index scoped) (:wait scoped)
		 (((scoped no))
		  ((scoped #(under yes))
		   (binder ((gap yes))))))
	    (alt mood-bound-nominal (:index mood)
	      (((mood bound-nominal-declarative))
	       ((mood bound-nominal-subjunctive)
		(modality none)
		(epistemic-modality none)
		(deontic-modality none)
		(process ((ending root)))))))

	   ;; Added by JR-1/18/93
	   ((mood bound-adverbial)))))

       ;; relative -- mapping scope/role is done in voice system.
       ;; Just indicate here that scope has a gap.
       ((mood #(under relative))
	(generic-mood relative)
	;; JR-note: origin of the dgsB1c failure
	;; (dative-move no)
	(scope ((gap yes)))))))

   ((mood #(under non-finite))
    (modality none)
    (epistemic-modality none)
    (deontic-modality none)
    (alt non-finite-moods (:index mood)
      (((mood imperative)
	(generic-mood imperative)
	(process ((ending root) (voice active)))
	(innermost-role ((alt imperative-subject (((gap yes)) none))))
	(pattern (stop-header dots start dots)))
       ((pattern (stop-header dots binder dots start dots))
	;; - All cases can have a binder:
	;;   "BEFORE JUMPING, check your watch."
	;;   "We must discover HOW TO DO IT."
	;;   "AS SOON AS KOED BY IRON MIKE, he found himself a millionaire."
	;; - All cases can be conjoined together:
	;;   "The box accessible to all,
        ;;    burned by the sun and bulging under cover."
	;;   "The man crushed by love,
        ;;    now knowing what love is and happy about it."
	(generic-mood embedded-mood)
	(alt non-finite-binder
	  (((binder none)) ((binder ((cat ((alt (given conj)))))))))
	(alt embedded-moods (:index mood)
	  (((mood present-participle)
	    (process ((ending present-participle))))

	   ((mood past-participle)
	    (process ((ending past-participle)
		      (tensed-feature ((gap yes)))
		      (voice passive))))

	   ((mood verbless)
	    (process ((type ascriptive) (gap yes))))

	   ;; Bare-infinitive cf. Quirk p.993
	   ;; "RATHER THAN SHOOT, Bo made the perfect pass."
	   ((mood #(under bare-infinitive))
	    (process ((ending root))))

	   ;; For all other variants of infinitive -
           ;; ending infinitive with a "to".
	   ;; wh-infinitive is an embedded question: Ruth knows which letter to open, where to go.
	   ((mood infinitive)
	    (process ((ending infinitive)))
	    (alt infinitive-scope
	      (((control (not (subsume 'wh-infinitive #@{^ mood}))))
	       ((mood #(under wh-infinitive))
		(binder none)
		(scope ((gap yes)))))))))))))))

(def-alt subject-mood
  (:demo "Is a subject required or does it need a special treatment?")
  (
   ;; Moods w/ possibly absent subject due to question scoping
   ((mood ((alt subject-mood-scoped (wh #(under wh-nominal)))))
    (alt scoped-subject
         (:wait {^ synt-roles subject})
         (((synt-roles ((subject given))))
          ((scope {^ synt-roles subject})))))

   ;; Moods w/ obligatory subjects
   ((mood ((alt subject-mood-obligatory (declarative yes-no bound relative))))
    (synt-roles ((subject given))))

   ;; Moods w/ possibly absent subject due to control by embedding clause
   ;; Default is no subject unless (controlled none)
   ((mood ((alt (past-participle verbless))))
    (alt controlled-subject
         (:wait controlled)
         (((synt-roles ((subject given)))
           (controlled none))
          ((synt-roles ((subject none))))
          ((synt-roles ((subject given)))
           (controlled {^ synt-roles subject})
           (controlled ((gap yes))))
	  ;; the letter looked at by Ruth, with controlled on the prepositional phrase
	  ((control (controls-passive-phrase path))
	   (synt-roles ((subject ((gap yes)))))))))

   ((mood present-participle)
    (alt present-participle-subject
      (
       ;; For nominal functions,
       ;; subject present ==> possessive (or objective) case - t13
       ((synt-roles ((subject given)))
	(controlled none)
	(synt-funct ((alt (#(under synt-role) none))))
	(synt-roles
	 ((subject ((cat np)
		    (gap none)
		    (syntax
		     ((case ((alt (possessive-determiner objective)))))))))))
       ((synt-roles ((subject given))))
       ((synt-roles ((subject none))))

       ;; If subject absent it is controlled by embedding clause
       ((controlled ((gap yes)))
	(controlled {^ synt-roles subject}))
       ((control (controls-passive-phrase path))
	(synt-roles ((subject ((gap yes)))))))))

   ((mood to-infinitive)
    ;; Allows only controlled subjects
    (alt to-infinitive-controlled-subject
	(((synt-roles ((subject given)))
	  (synt-roles ((subject ((gap yes)))))
	  (controlled {^ synt-roles subject}))
	 ((synt-roles ((subject none))))
	 ;; The letter wants to be looked at, with controlled on the prepositional phrase
	 ((control (controls-passive-phrase path))
	  (synt-roles ((subject ((gap yes)))))))))

   ((mood bare-infinitive)
    ;; Allows only controlled subjects
    (alt bare-infinitive-controlled-subject
	(((synt-roles ((subject given)))
	  (synt-roles ((subject ((gap yes)))))
	  (controlled {^ synt-roles subject}))
	 ((synt-roles ((subject none))))
	 ;; The letter wants to be looked at, with controlled on the prepositional phrase
	 ((control (controls-passive-phrase path))
	  (synt-roles ((subject ((gap yes)))))))))

   ((mood for-to-infinitive)
    ;; Requires present and ungaped subject (in objective case)
    ;; present means a cat is given
    (synt-roles ((subject given)
		 (subject ((cat given)
			   (gap none)
                           (syntax ((case objective)))))))
    ;; If this is the case - add a for
    (pattern (stop-header dots for start dots))
    (for ((cat prep) (lex "for"))))

   ((mood imperative)
    ;; Subject absent or gapped
    (synt-roles ((alt imperative-subject
                      (((subject none))
                       ((subject ((gap yes)))))))))))



;; ============================================================
;; DISPLACED CONSTITUENT
;; ============================================================

;; What can be controlled:
;; - Non-finite:
;;   Subject:
;;   - Subject of infinitive controlled by object:
;;     I want you to do it.
;;   - Subject of infinitive controlled by subject:
;;     I promise you to do it.
;;   Object:
;;   - This is the proper thing to do.
;;   Others:
;;   - This is the place in which to be.
;;   - This is the author whose book to buy.
;;   - It is too hard to cut.
;;   - Suspected burglar really didn’t know whose house he was breaking into.
;; Find pointer to controlled realization - this is controller.
;; Simplify - gap the controlled.
(def-alt controller-constituent
  (:wait {^ controlled synt-funct})
  ;; Gap the controlled constituent if found.
  (((controlled ((synt-funct given)))
    (controller {^ controlled}))
   ((controlled ((realization head)))
    (controller {^ controlled}))
   ((controller {^ controlled realization}))))

(def-alt displaced-constituent (:index mood)
  ;; This wait is necessary for long distance dependencies: you need to
  ;; wait until the scoped constituent is mapped in the embedded clauses
  ;; before processing it.
  (:wait {^ scope synt-funct})
  (((mood yes-no)
    ;; No displaced component except inversion of verb/subject
    ;; Adverb remains in regular position (unlike notf which is fronted).

    (pattern (stop-header dots fronted-aux fronted-not start dots)))

   ((mood wh)
    (:& scoped-question)
    ;; Add the question element in front.
    ;; (In "who never owned this book" nothing else is fronted: see inversion in verb-group.lisp)
    (pattern
     (stop-header dots question after-question fronted-aux fronted-not start dots)))

   ((mood #(under wh-nominal))
    (:& scoped-question)
    (pattern (stop-header dots question dots start dots))
    (alt wh-ever
      (;; whoever, whatever, wherever; for whichever letter see ever-in-scope
       ((control (and (subsume 'wh-ever-nominal #@{^ mood}) (not (asks-itself '{^ scoper} path))))
	(question ((punctuation ((append-after "ever"))))))
       ((control (not (and (subsume 'wh-ever-nominal #@{^ mood}) (not (asks-itself '{^ scoper} path)))))))))

   ;; MOOD RELATIVE
   ((mood relative)
    ;; Find pointer to scope realization - this is scoper.
    (alt relative-scope-realization
         (;; The prepositional phrase, as in scoped-question: the nurses by whom the letter was opened
	  ((control (consp #@{^ scope realization}))
	   (scoper {^ scope realization}))
	  ((scope ((synt-funct given)))
	   (scoper {^ scope}))
	  ((scope ((realization head)))
	   (scoper {^ scope}))
	  ((scoper {^ scope realization}))))
    (scoper ((gap yes)
	     (displaced relative)
	     (clause-level ((scoped yes)))
	     (relative-marker {^2 scope relative-marker})
	     (relative-embedded {^2 scope relative-embedded})))
    (pattern (stop-header relative-marker dots start dots))

    (:! relative))

   ;; Which letter to open, how to open it.  There is no tensed verb to invert.
   ((mood #(under wh-infinitive))
    (:& scoped-question)
    (pattern (stop-header dots question after-question dots start dots)))

   ;; OTHER MOODS -- Nothing to do here
   ((mood declarative))
   ((mood bound-nominal-declarative))
   ((mood bound-nominal-subjunctive))
   ((mood bound-adverbial))
   ((control (not (subsume 'wh-infinitive #@{^ mood})))
    (mood non-finite))))

(def-conj scoped-question
  ;; Find pointer to scope realization - this is scoper.
  (alt wh-scope-realization
       (;; By which two of the nurses was the letter opened?  The realization of the role is the
	;; prepositional phrase, but the partitive in it has a synt-funct too.
	((control (consp #@{^ scope realization}))
	 (scoper {^ scope realization}))
	((scope ((synt-funct given)))
	 (scoper {^ scope}))
	((scope ((realization head)))
	 (scoper {^ scope}))
	((scope ((realization given)))
	 (scoper {^ scope realization}))))
  (scoper ((gap yes)
	   (displaced question)
	   (clause-level ((scoped yes)))
	   (question-pronoun {^2 scope question-pronoun})
	   (question-embedded {^2 scope question-embedded})))
  ;; A question about a prepositional phrase keeps the preposition: On whom did Ruth depend?
  ;; An adverbial with a pronoun of its own (where, when, how) has (question-embedded no).
  (alt question-preposition
    (((control (and (subsume 'pp #@{^ scope cat}) (not #@{^ scope question-embedded})))
      (scope ((question-embedded yes))))
     ((control (not (and (subsume 'pp #@{^ scope cat}) (not #@{^ scope question-embedded})))))))
  ;; Ruth and Peter opened the letter.  Who opened the letter?
  (alt scope-person
    (((control (person-inside '{^ scope} path))
      (scope ((animate yes))))
     ((control (not (person-inside '{^ scope} path))))))
  (alt question-words
    (;; Which letter did Ruth open?  In which garden did she sleep?
     ((control (asks-itself '{^ scoper} path))
      (:! displaced-itself))
     ;; What did Ruth open?  Where did she sleep?
     ((control (not (asks-itself '{^ scoper} path)))
      (:! question-embedded)))))


;; A wh-ever-nominal with a scope that asks itself: whichever letter Ruth opened, in however many gardens she slept.
;; Ever is in the noun phrase, and must be there before that is unified (see ever-inside in np.lisp).
(def-alt ever-in-scope
  (((control (not (and (subsume 'wh-ever-nominal #@{^ mood}) (asks-itself '{^ scope} path)))))
   ((control (and (subsume 'wh-ever-nominal #@{^ mood}) (asks-itself '{^ scope} path)))
    (alt ever-in-np
      (((control (prepositional (leads-to '{^ scope} path)))
	(scope ((np ((wh-ever yes))))))
       ((control (not (prepositional (leads-to '{^ scope} path))))
	(scope ((wh-ever yes)))))))))


;; The question is the displaced constituent itself: Which letter did Ruth open?  In which garden did she sleep?
;; It is gapped in its own place, and the question has all its parts.
;; The same with a relative marker: the nurses, to two of whom Peter gave the letter
(defmacro def-displaced-itself (name front embedded)
  (flet ((parts-of (constituent)
	   (mapcar #'(lambda (part) (list part (path-extend constituent part)))
		   '(pattern punctuation formality html
		     adverb determiner cardinal ordinal describer classifier head qualifier ;; noun phrases
		     all part prep part-of quantity unit				    ;; partitives, measures
		     pre-conj constituent1 constituent2 conjunction constituent rest)))	    ;; conjunctions
	 (value-of (path) `(gdp *input* (absolute-path ',path path))))	;; as #@ does
    `(def-alt ,name
       (;; By which nurse was the letter opened?  The noun phrase, which is the scope, is gapped too.
	((control (prepositional (leads-to '{^ scoper} path)))
	 (cset ((+ scoper) (- ,front)))
	 (,front ((pattern (focusing-adverb prep np focusing-after))
		    (punctuation {^2 scoper punctuation})
		    (prep {^2 scoper prep})
		    (np ,(parts-of '{^3 scoper np})))))
	;; To which nurse does Dan think Peter sent the letter?  The preposition is not in the gap.
	((control (preposition-to-add #@{^ scoper synt-funct}
				      ,(value-of (path-extend '{^ scope} embedded)) #@{^ scope question-prep lex}))
	 (cset ((+ scoper) (- ,front)))
	 (,front ((pattern (focusing-adverb prep np focusing-after))
		    (punctuation {^2 scoper punctuation})
		    (prep {^2 scope question-prep})
		    (prep ((cat prep)))
		    (np ,(parts-of '{^3 scoper})))))
	((control (not (or (prepositional (leads-to '{^ scoper} path))
			   (preposition-to-add #@{^ scoper synt-funct}
					       ,(value-of (path-extend '{^ scope} embedded))
					       #@{^ scope question-prep lex}))))
	 (cset ((+ scoper) (- ,front)))
	 (,front ,(parts-of '{^2 scoper})))))))

(def-displaced-itself displaced-itself question question-embedded)
(def-displaced-itself relative-itself relative-marker relative-embedded)


;; A pronoun has the syntax of the noun phrase that it stands for, except partitive:
;; Who opened the letter?, for some of the nurses opened it
(def-conj syntax-of-scoper
  (syntax ((animate {^3 scoper syntax animate})
	   (number {^3 scoper syntax number})
	   (gender {^3 scoper syntax gender})
	   (case {^3 scoper syntax case})
	   (person {^3 scoper syntax person})
	   (definite {^3 scoper syntax definite})
	   (distance {^3 scoper syntax distance})
	   (countable {^3 scoper syntax countable}))))


(def-alt question-embedded (:index (scope question-embedded))
  ;; scope is a path to a semantic constituent on which the question is asked.
  ;; We expect to find in the semantic constituent the realization link to
  ;; the syntactic complement realizing it plus the following information:
  ;; question-embedded yes/no which determines whether the question is a
  ;; pronoun or a prep pronoun.
  ;; In the syntactic const. we find the prep to use for embedded questions
  ;; and the question-pronoun to use.
  ;; Default for embedded is no.
  ;; ***** Should check for other cats (adverb, ap).
  ;; ***** Should check features of verb to decide whether
  ;; ***** to use a pp or an np as question element
  ;; "To which house did you go?": see displaced-itself.
  ;; The features needed to determine a relative or question pronoun are:
  ;; case, restrictive, animate, possessive.
  ;; We pass them explicitly so that we do not depend on the cat affected
  ;; to the scoped constituent.
  (;; (interrogative yes) on an adjective: How tired is Ruth?  (after SURGE 2.3)
   ((scope ((cat #(under ap))
	    (interrogative #(under yes))))
    (cset ((+ question)))
    (modifier-refused #(external how-refused))
    (modifier-refused none)
    (question ((cat ap)
	       (lex {^2 scoper lex})
	       (head {^2 scoper head})
	       (modifier ((cat adv) (lex "how")))
	       (classifier {^2 scoper classifier})
	       (qualifier {^2 scoper qualifier}))))
   ;; and on an adverb: How quickly did Ruth open the letter?
   ((scope ((cat #(under adv))
	    (interrogative #(under yes))))
    (cset ((+ question)))
    (modifier-refused #(external how-refused))
    (modifier-refused none)
    (question ((cat adv)
	       (lex {^2 scoper lex})
	       (modifier ((cat adv) (lex "how")))
	       (qualifier {^2 scoper qualifier}))))
   ((scope ((question-embedded no)))
    (question {^ scoper question-pronoun})
    (question ((cat question-pronoun)
	       (restrictive {^2 scope restrictive})
	       (animate {^2 scope animate})
	       (possessive {^2 scope possessive})
	       (:& syntax-of-scoper)
	       (semantics ((index {^3 scoper semantics index})))))
    (alt question-embedded-question
         (((question ((lex given)))
	   (cset ((- question))))
	  ((cset ((+ question)))))))
   ((scope ((question-embedded yes)))
    (cset ((+ question)))
    (question ((cat pp)
	       (alt question-embedded-prep
                    (((prep {^2 scope question-prep})
		      (prep ((lex given))))
		     ;; but not the of of a partitive: By whom was it opened?, for two of the nurses
		     ((control (not (subsume 'partitive #@{^2 scope cat})))
		      (prep {^2 scope prep})
		      (prep given))
		     ((prep {^2 scoper prep})
		      (prep given))
		     ((prep ((lex "of"))))))
	       (np {^2 scoper question-pronoun})
	       (np ((cat question-pronoun)
		    (restrictive {^3 restrictive})
		    (restrictive {^3 scope restrictive})
		    (animate {^3 scope animate})
		    (possessive {^3 scope possessive})
		    (syntax ((case objective)))
		    ;; not the describers: With whom?, not With whom old?
		    (semantics ((index {^4 scoper np semantics index})))))
	       ;; If lex for pronoun is already given don't bother with it.
	       (alt (((np ((lex given)))
		      (cset ((- np prep))))
		     ((cset ((+ np) (- prep)))))))))))



;; Where the pronoun is in a phrase that is the relative marker (see relative-part in types.lisp)
(defmacro def-relative-pronoun (&rest places)
  `(def-alt relative-pronoun
     ,(mapcar #'(lambda (place)
		  `((control (equal (relative-part (leads-to '{^ scoper} path)) ',place))
		    (relative-pronoun ,(path-append '{^ scoper} (make-path :l place)))))
	      places)))

(def-relative-pronoun
  (part-of) (qualifier np) (possessor)			;; two of whom, the author of which, whose letter
  (np part-of) (np qualifier np) (np possessor))	;; to two of whom, in the garden of which, in whose garden


(def-alt relative (:index (scoper relative-embedded))
  (:demo "Is the relative clause simple or embedded in a PP?")
  (:wait (({^ scope cat} #(under lexical-cat))))
  (;; The phrase has the relative pronoun inside, given in the input, and is in front as a whole:
   ;; the nurses, two of whom opened the letter; the letter, the author of which slept;
   ;; the nurses, to two of whom Peter gave the letter; the nurse whose letter Ruth opened
   ((control (relative-part (leads-to '{^ scoper} path)))
    (mood simple-relative)
    (scoper ((gap yes)))
    (:! relative-pronoun)
    (alt relative-pronoun-animate
      (((control #@{^2 semantics index animate})
	(relative-pronoun ((animate {^3 semantics index animate}))))
       ((control (not #@{^2 semantics index animate})))))
    (relative-pronoun ((restrictive no)
		       (number {^3 semantics index number})))
    (cset ((- relative-pronoun)))
    (:! relative-itself))

   ((mood simple-relative)
    (control (not (relative-part (leads-to '{^ scoper} path))))
    ;; Example: the woman who lives there
    ;;          the man whom I know
    ;;          the reason why I came
    ;; Simple relative is the qualifier of an NP. The NP
    ;; is a constituent of the relative clause, as indicated
    ;; by the scope constituent:
    ;; if NP is medium, do (scope ((role medium))) in the relative
    ;; clause. Scope inherits the relevant features from the
    ;; head of the enclosing NP.

    (alt simple-relative-scoper
      (;; An adverbial with its own marker is not always a noun phrase:
       ;; the garden where Ruth slept
       ((scoper ((synt-funct #(under synt-adverbial))
		 (relative-embedded #(under no)))))
       ((scoper ((cat simple-np)
		 (lex {^3 head lex})
		 (semantics ((index {^4 semantics index}))))))))
    ;; It follows from the index, but who or that needs it now: the nurse who opened the letter
    (alt simple-relative-animate
      (((control #@{^ scoper semantics index animate})
	(scoper ((animate {^ semantics index animate}))))
       ((control (not #@{^ scoper semantics index animate})))))
    (scoper ((gap yes)
	     (relative-embedded no)))
    (relative-marker {^ scoper relative-marker})
    (relative-marker ((cat relative-pronoun)
		      (restrictive {^2 scope restrictive})
		      (animate {^2 scope animate})
		      (possessive {^2 scope possessive})
		      (restrictive {^2 restrictive})
		      (:& syntax-of-scoper)
		      ;; not the describers: the letter that Ruth opened, also if (lex "old") is in the affected
		      (semantics ((index {^3 scoper semantics index})))))
    (alt relative-marker-restrictive
         (((relative-marker ((lex given)))
	   (cset ((- relative-marker))))
	  ;; The man that your father is.  Never who for what somebody is.
	  ((scope ((synt-funct #(under subj-comp))))
	   (relative-marker ((restrictive #(under yes))
			     (lex "that")))
	   (cset ((- relative-marker))))
	  ;; Rule (Winograd p.479 B.1.4)
	  ;; Stylistic rule: restrictive pronoun -> that vs. which
	  ;; for animate, keep who in any case.
	  ((relative-marker ((restrictive #(under yes))
			     (animate no)
			     (lex "that")))
	   (cset ((- relative-marker))))
          ((use-that #(under yes))
           (cset ((- relative-marker)))
           (relative-marker ((lex "that"))))
	  ((cset ((+ relative-marker)))))))

   ;; possessive relative - scope is NOT determiner of an NP
   ;; it is the whole NP because you need to displace the whole thing around:
   ;; Ex: "The man WHOSE CAR I WASH [trace]."
   ;; If you had trace on {affected possessor} and were not defining
   ;; possessive-relative as a separate mood, you would get:
   ;; "The man WHOSE I WASH [trace] CAR."
   ((mood #(under possessive-relative))
    ;; @@Todo: clean up the dative-move vs. lexical-role story.
    ;; Must force dative-move to no
    ;; (dative-move no)
    ;; ***** Copying any type of NP in any form (annoying).
    ;; Done here only for common and partitive.
    ;; @@Todo: example with partitive scoper
    (alt possessive-relative-marker
         (((scoper ((cat #(under partitive))))
	   (relative-marker ((cat partitive)
			     (part {^2 scoper part})
			     (part-of {^2 scoper part-of})
			     (part-of ((possessor ((cat relative-pronoun)))))
			     (all {^2 scoper all})
			     (prep {^2 scoper prep}))))
	  ;; Note: need to process scoper here otw all the features at the
	  ;; top level of the NP won't be propagated as needed into head
	  ;; and others (syntax...).  So add it to cset.
	  ;; Otherwise wouldn't work with:
	  ;; "The soil, whose layers are topsoil and subsoil."
	  ;; as number wouldn't be processed correctly - credit to Charles
	  ;; Brendan Callaway for finding this bug.
	  ((scoper ((cat np)))
	   (cset ((+ scoper relative-marker)))
	   (relative-marker ((cat np)
			     (lex {^2 scoper lex})
			     (head {^2 scoper head})
			     (possessor ((cat relative-pronoun)))
			     (cardinal {^2 scoper cardinal})
			     (ordinal {^2 scoper ordinal})
			     (reference {^2 scoper reference})
			     (semantics {^2 scoper semantics})
			     (syntax {^2 scoper syntax})
			     (describer {^2 scoper describer})
			     (classifier {^2 scoper classifier})
			     (qualifier {^2 scoper qualifier}))))
          ;; Embedded possessive relative:
          ;; They know by whose boat he has been crushed.
	  ((scoper ((cat pp)
                    (relative-embedded yes)
                    (np ((semantics ((index {^5 semantics index})))))))
           (relative-marker ((cat pp)
                             (prep {^2 scoper prep})
                             (np ((cat np)
                                  (lex {^3 scoper np lex})
                                  (head {^3 scoper np head})
                                  (possessor ((cat relative-pronoun)))
                                  (cardinal {^3 scoper np cardinal})
                                  (ordinal {^3 scoper np ordinal})
                                  (reference {^3 scoper np reference})
                                  (semantics {^3 scoper np semantics})
                                  (syntax ((case objective)))
                                  (describer {^3 scoper np describer})
                                  (classifier {^3 scoper np classifier})
                                  (qualifier {^3 scoper np qualifier})
                                  (restrictive {^3 scoper np restrictive})
                                  (animate {^3 scoper np animate})))))
           (cset ((+ scoper relative-marker))))
          )))

   ;; embedded relative - scope is within a PP
   ((mood embedded-relative)
    (control (not (relative-part (leads-to '{^ scoper} path))))
    (scoper ((relative-embedded yes)))
    ;; Example: the box in which we store the elixir
    ;;          an experience the likes of which you have never seen
    ;; Bind scope to embedding np head
    (scoper ((np ((semantics ((index {^5 semantics index})))))))
    (relative-marker ((cat pp)
		      (pattern (focusing-adverb prep np focusing-after))
		      (alt relative-embedded-prep
			(((prep {^2 scoper question-prep})
			  (prep ((lex given))))
			 ((prep {^2 scoper prep}))))
		      (prep ((cat prep)))
		      (np {^2 scoper relative-marker})
		      (np ((cat relative-pronoun)
			   (syntax ((case objective)))
			   (restrictive {^3 scope restrictive})
			   (animate {^3 scope animate})
			   (possessive {^3 scope possessive})
			   (semantics ((index {^4 scoper np semantics index})))))))
    (alt embedded-relative-marker
         (((relative-marker ((np ((lex given)))))
	   (cset ((- relative-marker))))
	  ((cset ((+ relative-marker)))))))

   ;; ***** be-deleted not implemented [From Winograd]
   ;; Actually debatable whether useful: in the meantime, can
   ;; generate them as AP in qualifier (cf note below on
   ;; criteria to distinguish adjectives and participles).
   ;; Example: Goldwater /who was/ crushed by his defeat
   ;;          the team /that is/ expected to win
   ;;          an enchanting island /that is/ waiting to be seen
   ;; NOTE: This is replaced by the following construct:
   ;; qualifier of an NP as:
   ;; ((qualifier ((cat clause)
   ;;              (mood past-participle)
   ;;              (controlled {path to implicit participant filled by head}))))
   #+ignore((mood be-deleted-relative))

   ;; wh-nominal and wh-ever-nominal are bound moods: see alt mood.
   ;; Example: What they did next was surprising
   ;;          Whoever did it will be sorry
   ;;          They were amazed at which one they chose
   ;;          I couldn't believe how many people understood
   ;; With an infinitive it is a wh-infinitive: Ruth knows which letter to open
   ;; To rework when nominalization is implemented [cf Vendler]
   ))


;; ============================================================
;; TAG QUESTIONS
;; ============================================================
;; (tag yes)               Ruth slept, didn't she?       Ruth never slept, did she?    Open the letter, won't you?
;; (tag same)              Ruth slept, did she?          the polarity of the clause    Open the letter, will you?
;; (tag ((lex "right")))   Ruth slept, right?            any words
;; In statements and commands, at the end: after all the adverbials, before an addressee.  In a conjunction it is in
;; the last conjunct.  tag-question has an auxiliary, not, and a pronoun for the subject.  For the auxiliary see
;; tag-of-verb in verb-group.lisp, for the rest the functions under tag questions in types.lisp.

;; The branches exclude each other: a second one for a clause without a tag would double the search.
(def-alt tag
  (((control (not (has-tag path))))
   ((control (has-tag path))
    (alt tag-possible
      (((control (tag-possible path))
	(alt tag-kind
	  (((control (tag-words (leads-to '{^} path)))
	    (tag ((cat ((alt (given phrase))))))
	    (tag-question {^ tag}))
	   ((control (not (tag-words (leads-to '{^} path))))
	    (cset ((- tag)))
	    (tag-question ((cat tag-question)))
	    (:! tag-polarity)
	    (:! tag-subject))))
	(tag-question ((punctuation ((before ((alt (given ","))))))))
	;; The question mark comes last: Ruth slept, didn't she, Peter?
	(alt question-mark
	  (((control (eq #@{^ addressee position} 'end))
	    (addressee ((punctuation ((after ((alt (given "?")))))))))
	   ((control (not (eq #@{^ addressee position} 'end)))
	    (tag-question ((punctuation ((after ((alt (given "?"))))))))))))
       ;; Fail without trying another voice: see define-bk-class in gr-modular.lisp
       ((control (not (tag-possible path)))
	(tag-refused yes)
	(tag-refused none)))))))

(def-alt tag-polarity
  (((control (negative-tag path))
    (tag-question ((polarity negative))))
   ((control (not (negative-tag path)))
    (tag-question ((polarity positive))))))

(def-alt tag-subject
  (((control (eq (tag-subject path) 'you))
    (tag-question ((aux ((lex "will") (cat modal)))
		   (subject ((cat personal-pronoun) (person second))))))
   ((control (not (eq (tag-subject path) 'you)))
    (cset ((- tag-aux)))
    (alt tag-verb
      (((control (not (has-cleft path)))
	(process ((tagged yes)))
	(tag-aux {^ process tag-aux}))
       ;; It was Ruth who opened the letter, wasn't it?
       ((control (has-cleft path))
	(cleft-clause ((process ((tagged yes)))))
	(tag-aux {^ cleft-clause process tag-aux}))))
    (tag-question ((aux ((lex {^3 tag-aux lex})
			 (cat {^3 tag-aux cat})
			 (ending {^3 tag-aux ending})
			 (tense {^3 tag-aux tense})
			 (auxiliary {^3 tag-aux auxiliary})))))
    (alt tag-pronoun
      (;; Everyone is tired, aren't they?
       ((control (eq (tag-subject path) 'they))
	(tag-question ((aux ((person third) (number plural)))
		       (subject ((cat personal-pronoun) (person third) (number plural))))))
       ((control (not (eq (tag-subject path) 'they)))
	(tag-question ((aux ((person {^3 tag-aux person})
			     (number {^3 tag-aux number})))))
	(alt tag-pronoun-of-subject
	  (((control (eq (tag-subject path) 'same))
	    (tag-question ((subject ((cat personal-pronoun)
				     (index {^3 synt-roles subject index}))))))
	   ((control (eq (tag-subject path) 'there))
	    (tag-question ((subject ((cat demonstrative-pronoun)
				     (lex "there")
				     (number {^3 synt-roles subject number}))))))
	   ((control (eq (tag-subject path) 'this))
	    (tag-question ((subject ((cat personal-pronoun)
				     (person third)
				     (gender neuter)
				     (number {^3 synt-roles subject number}))))))
	   ((control (eq (tag-subject path) 'it))
	    (tag-question ((subject ((cat personal-pronoun)
				     (person third)
				     (gender neuter)
				     (number singular))))))))))))))

;; Cat tag-question: its parts are given by the clause
(def-conj tag-question
  (cat tag-question)
  ;; Its cat is that of a verb or a modal, which only the morphology knows (as fronted-aux)
  (cset ((- aux)))
  (subject ((syntax ((case subjective)))))
  (alt tag-not (:index polarity)
    (((polarity positive)
      (pattern (aux subject)))
     ((polarity negative)
      (not ((cat adv) (lex "not")))
      (alt tag-contraction (:wait {^ aux lex})
	(((control (not-contracted path))
	  (pattern (aux not subject)))
	 ((control (not (not-contracted path)))
	  (pattern (aux subject not)))))))))

;; ============================================================
(provide "mood")
;; ============================================================
