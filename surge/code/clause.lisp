;;; -*- Mode:Lisp; Syntax:Common-Lisp; Package: -*-
;;; -----------------------------------------------------------------------
;;; File:         clause.lisp
;;; Description:  Grammatical systems for clause
;;; Author:       Michael Elhadad & Jacques Robin
;;; Created:      19 Dec 1991
;;; Modified:     07 Jul 92 - added past-participle mood treatment
;;;               14 Jul 92 - added Karen's constraint on pronoun/dative-move
;;;               18 Aug 92 - added adverb
;;;               17 Nov 92 - Jacques Robin commented out waits for lex-cat
;;;               27 Nov 92 - Jacques Robin added predicate-modifiers,
;;;                           and disjuncts, subdivided adjuncts into
;;;                           predicate-adjuncts and sentence-adjuncts,
;;;                           moved out the mood code to a mood.l file
;;;                           Also changed patterns.
;;;                5 Jul 95 - SURGE 2.2 VERSION
;;;                         - added clause-level/embedded
;;;                           which is different from scoped
;;;                           (eg, "Who is coming" is scoped but not embedded);
;;;                           embedded is necessary to determine if subject
;;;                           inversion (eg,  "What happens" vs.
;;;                           "What do you think happens") is required
;;;                         - added alt focus
;;;                6 Nov 95 - removed hard-wired "by" for passive-prep in
;;;                           alt by-obj-cat
;;;               12 May 96 - changed object-subcat to allow wh-clauses
;;;                           as in "Ask him what it is".
;;;               28 Dec 26 - SURGE 2.4 VERSION
;;;                         - An object keeps the case that is given (himself)
;;;                         - A clause as subject or object without a mood:
;;;                           that, if it has a subject of its own (open-mood)
;;;                         - After SURGE 2.3 (Charles Callaway): interjection,
;;;                           response, addressee; pre-adverb, internal-adverb,
;;;                           post-adverb; particle-position; verb-fronted;
;;;                           reflexive verbs; clauses as complements; direct
;;;                           speech (def-conj quotation)
;;;                         - Who is tired? for: I am tired
;;;                           (subject-verb-agreement)
;;;                         - Ruth was told by Peter that the letter was open
;;;                         - By her opening it, by what she said (by-obj-cat)
;;;               29 Dec 26 - Only roles of circum in the places for adverbials,
;;;                           each in one place (legal-places)
;;;                         - Added mid-adverbial; final-adverbial has a place of
;;;                           its own, after end-adverbial-5
;;;                         - focusing-1, focusing-2, focusing-3 (focusing.lisp)
;;;                         - Verb phrase ellipsis: Peter did too
;;;                         - Tag questions (tag in mood.lisp)
;;;                         - Clefts (cleft.lisp), topicalization (topic.lisp),
;;;                           inversion (inversion.lisp)
;;;               30 Dec 26 - The letter was looked at by Ruth: focus on the phrase or
;;;                           on its np (passive.lisp)
;;;                         - Ruth put up with the letter (particle-position)
;;;                         - Ruth, however, slept (parenthetical.lisp); position in
;;;                           interjection, and middle in addressee
;;;                         - The more Ruth sleeps (correlation.lisp)
;;;                         - Ruth seems to sleep, Peter seems to (raising.lisp)
;;;                         - A constituent without a category is not It is; no future
;;;                           in an infinitive (category-refused, tense-possible)
;;;                         - tpattern and aspect can be in the clause, like tense
;;;                           (tense-by-tpattern, tense-refused)
;;; -----------------------------------------------------------------------
;;; FUF - a functional unification-based text generation system. (Ver. 5.4)
;;;
;;; Copyright (c) 1987-2027 by Michael Elhadad.
;;;
;;; Released under the MIT License. See the file LICENSE.
;;; -----------------------------------------------------------------------

(in-package "FUG5")

(def-conj clause-pattern
  (pattern (dots stop-header dots
                 front-adverbial-1 after-front-1 front-adverbial-2 after-front-2
                 dots start dots stop-kernel focusing-before-adverbials
                 end-adverbial-1 end-adverbial-2 end-adverbial-3
                 end-adverbial-4 end-adverbial-5 focusing-final final-adverbial before-cleft-end cleft-end
                 parenthetical-end tag-question
                 end-addressee))
  (cset ((- stop-header start stop-kernel)))
  ;;  (pattern (dots stop-header (* {^ next-to-header}) dots))
  ;;  (cset ((- next-to-header)))
)

;;; BRANCH FOR SIMPLE-CLAUSE
(def-conj simple-clause
  ;; Not a constituent without a category, or a clause without anything in it: It is.
  ;; Fail without trying more: see define-bk-class in gr-modular.lisp
  (category-refused #(external category-refused))
  (category-refused none)
  (cat simple-clause)
  (generic-cat clause)
  (complex none)

  ;; Some shorthands that are used for convenience...
  (verb {^ process})
  (proc {^ process})
  (partic {^ participants})
  (lex-roles {^ lexical-roles})
  (circum   {^ circumstances})
  (pred-modif {^ predicate-modifiers})

  ;; Only roles of circum in the places for adverbials, and each in one place
  (control (legal-places path))

  (process ((type {^ process-type})
            (dative-move {^2 dative-move})
            (subcat {^2 oblique})))
  (process-type {^ process process-type})

  ;; (tpattern ((:et :before :st))): Ruth read the letter.   See tpat.lisp
  (tense #(external tense-by-tpattern))
  (tense-refused #(external tense-refused))
  (tense-refused none)

  ;; No modal in imperatives, infinitives and participles.  It is also a part of
  ;; mood, but there the clause would fail only after all the voices are tried.
  (alt non-finite-modality
    (((control (not (subsume 'non-finite #@{^ mood}))))
     ((control (subsume 'non-finite #@{^ mood}))
      ;; *Ruth wants will sleep, for (tense future)
      (control (tense-possible path))
      (modality none)
      (epistemic-modality none)
      (deontic-modality none))))

  ;; General structure of a clause
  ;; lexical-roles      : semantic roles specific to a lexical item
  ;; participants       : semantic arguments of the process type
  ;; oblique            : obliqueness hierarchy of semantic arguments
  ;; synt-roles:        : syntactic arguments
  ;; predicate-modifiers: optional semantic roles refining the specification
  ;;                      of the clause predicate
  ;; circumstances      : optional semantic roles specifying the setting of
  ;;                      the clause as a whole
  ;; disjuncts          : peripheral movable optional syntactic constituents
  ;; sentence-adjuncts  : central movable optional syntactic constituents
  ;; predicate-adjuncts : non-movable optional syntactic constituents
  ;; relaters           : if, then, firstly, however, of course, I think (see parenthetical.lisp)
  ;; interjection       : Oh, the letter is open.  With (emphatic yes): Oh!  With (position middle): Ruth, alas, slept.
  ;; response           : Yes, the letter is open.
  ;; addressee          : Ruth, open the letter.  With (position end): Open the letter, Ruth.
  ;;                      With (position middle): This letter, Peter, is open.
  ;; headers            : news-genre - time - location - ...
  ;;
  ;; Processing of semantic arguments:
  ;; Map from partic -> oblique -> synt-roles.
  ;; OR Map from lexical-roles -> oblique from lexicon.
  ;; First stage is transitivity, second is voice.
  ;; Government pattern of verbs is specified under subcat which is
  ;; unified with synt-roles (ala Mel'cuk and vaguely subcat of HPSG).

  ;; Specify fset for all components
  (participants ((fset (agent affected created range
                        processor phenomenon
			sayer addressee verbalization
			carrier attribute
			identified identifier
			located location time
			possessor possessed))))

  (oblique ((fset (1 2 3 4 5 6 7 8))))

  (synt-roles
   ((fset (subject object iobject subj-comp obj-comp dative by-obj))))
  (innermost-role {^ oblique 1})

  (pred-modif
   ((fset (score manner means instrument comparison matter direction
                 distance location path origin destination duration time))))

  (circum
   ((fset (location location2 distance origin time time2 duration frequency
                    co-event reason result purpose behalf
                    condition concessive-condition concession contrast
                    exception inclusion substitution addition accompaniment
                    opposition manner means comparison matter standard
                    perspective to-loc from-loc at-loc on-loc in-loc))))

  (relaters ((fset (time cond comment))))
  (headers ((fset (1 2))))

  ;; Choice is either lexical-roles or partic or none but not both
  (alt type-of-roles
      (((lexical-roles none)
	(partic given))
       ((lexical-roles given)
	(partic none)
	(process-type lexical))
       ((lexical-roles none)
	(partic none)
        (oblique none)
	(alt (((process-type natural-phenom))
	      ;; JR 1/19/93 to avoid stub roles in mono-role imperative clauses
	      ((mood #(under imperative))
	       (process ((alt (((type #(under material))
				(effective #(under no)))
			       ((type #(under mental))
				(transitive #(under no))))))))
	      ((partic any)))))))

  (:! reflexive-process)
  (:! transitivity)
  (:! voice)
  (:& voice-synt-roles)
  (:! open-mood)
  (:! mood)
  (:! subject-mood)
  ;; END OF TREATMENT OF INHERENT PARTICIPANTS

  ;; Depends on adverbials
  (:! displaced-constituent)

  ;; If dative-move is not bound yet, it should be yes
  ;; Do not use dative-move if object is a pronoun
  ;; * Mary gave the library it.
  ;; Mary gave it to the library.
  (alt dative-move-default (:bk-class dative-move)
    (;; What did Mary tell Peter?  The constituent asked about has no cat of its own.
     ((control (same-place '{^ scope} '{^ oblique 3} path))
      (dative-move yes))
     ((dative-move yes)
      (control (not (same-place '{^ scope} '{^ oblique 3} path)))
      ;; clause: Mary told Peter that the letter was open.
      (oblique ((3 given)
		(3 ((cat ((alt (common proper clause)))))))))
     ;; @TODO: Revise this point: dative-move with lex-roles
     ((process-type lexical)
      (dative-move yes))
     ((dative-move no))))

  ;; It's me who opened the letter.
  (alt cleft-case
    (((control (not (cleft-objective path))))
     ((control (cleft-objective path))
      (synt-roles ((subject ((syntax ((case objective))))))))))

  ;; check cat of each syntactic role subcategorization system
  (:& subcat)

  (alt controlled (:wait {^ controlled})
    (((controlled none))
     ((:! controller-constituent)
      (controlled ((gap yes))))))

  ;; Process optional participants
  (:! old-circum)
  (:& relaters)
  (:! predicate-modifiers)
  (:! circumstantials)
  (:& clause-pattern)
  (:! clause-frame)
  (:& adverbs)
  (:! focusing-before-clause)

  ;; DISPLACED CONSTITUENT PROCESSING
  ;; for interrogative and relative mood, the constituent under scope
  ;; is displaced.  We handle it in this alternation.
  (alt scoped-determination (:index scope)
    (((scope none))
     ((scope given) (scope ((clause-level ((scoped yes))))))))

  ;; Every filler of a participant or an adjunct or a qualifier  will get
  ;; a synt-funct set to something else (subject, object, subj-comp, obj-comp,
  ;; qualifier) so it will not unify with main-clause here.
  (alt embedded-determination (:wait synt-funct)
    (((synt-funct main-clause) (embedded no))
     ((control (not (equal #@{^ synt-funct} 'main-clause)))
      (embedded yes))))

  ;; START OF GENERAL THINGS: ORDERING PLUS AGREEMENT
  ;; General things: arrange syntactic roles together and do the agreements.
  ;; The patterns are here of course.

  ;; Focus is a pointer to a semantic constituent on which focus is placed.
  ;; In general, we want to make the syntactic constituent which realizes the
  ;; focus the subject of the clause.  The focus-given alt checks which is
  ;; the syntactic constituent realizing focus.  realization can be:
  ;; HEAD: this means that the pointer is pointing to a semantic constituent
  ;; which is a trace in a relative clause, and is therefore realized
  ;; by the head of the NP.
  ;; In this case, we want the trace to be the subject.
  ;; A PATH: to the syntactic constituent realizing the focus.
  ;; Note: this only works for participants who can become subjects.
  ;; Clefts are in cleft.lisp, topics in topic.lisp.  Dislocation is not implemented: This letter, Ruth opened it.
  (alt focus
      (((focus none))
       ((focus given)
	(alt focus-given
	    (((focus ((synt-funct given)))
	      (focus {^ synt-roles subject}))
	     ((focus ((realization head)))
	      (focus {^ synt-roles subject}))
	     ((control (not (focus-not-subject path)))
	      (focus ((synt-funct none)
		      (realization {^2 synt-roles subject}))))
	     ;; The letter was looked at by Ruth, with the focus on the prepositional phrase
	     ((control (focus-on-passive-phrase path))))))))

  ;; Number and person agreement (verb is process)
  (verb ((cat verb-group)
	 (modality {^ ^ modality})
	 (adverb {^ ^ adverb})
	 (internal-adverb {^ ^ internal-adverb})
	 (epistemic-modality {^ ^ epistemic-modality})
	 (deontic-modality {^ ^ deontic-modality})
	 (tense  {^ ^ tense})
	 (tpattern {^ ^ tpattern})
	 (aspect {^ ^ aspect})
	 (polarity {^ ^ polarity})
	 (insistence {^ ^ insistence})
	 (raising {^ ^ raising})))
  (alt subject-verb-agreement (:index (synt-roles subject displaced))
    (;; It's me who is tired.  What is open is the letters.
     ((control (cleft-third-person path))
      (verb ((person third) (number singular))))
     ((synt-roles ((subject ((displaced #(under question))))))
      (alt question-agreement (:wait {^ synt-roles subject person})
	(;; I am tired.  Who is tired?
	 ((synt-roles ((subject ((person ((alt (#(under first) #(under second)))))
				 (animate yes)))))
	  (verb ((person third)
		 (number singular))))
	 ((verb ((person {^ ^ synt-roles subject person})
		 (number {^ ^ synt-roles subject number})))))))
     ((verb ((person {^ ^ synt-roles subject person})
	     (number {^ ^ synt-roles subject number}))))))

  ;; particle is for verbs like "take off"
  ;; This is for MOVABLE particles only.
  ;; non-movable particles should be treated as in the example in ir8.l
  (cset ((- particle)))
  (alt particle (:demo "Does the verb have a particle?")
    (:wait {^ verb particle})
    (((verb ((particle none))))
     ((verb ((particle given)))
      (particle ((cat adv)
		 (lex {^ ^ verb particle})))
      (:! particle-position))))

  ;; Default constituent ordering
  (alt verb-fronted (:index verb-fronted)
    (;; Only in statements, and only the simple present and past:
     ;; said Ruth, but Ruth will say, Ruth did not say, did Ruth say?
     ((verb-fronted #(under yes))
      (mood declarative)
      (process ((voice active)))
      (epistemic-modality none)
      (deontic-modality none)
      (control (and (member #@{^ tense} '(nil present past))
		    (member #@{^ polarity} '(nil positive))))
      (alt quotation-fronted
	(;; ``I know,'' said Ruth.
	 ((synt-roles ((object ((fronted #(under yes))))))
	  (pattern
	   (dots start {^ synt-roles object} process dots
		 {^ synt-roles subject} dots
		 {^ synt-roles iobject} dots
		 {^ synt-roles obj-comp} dots
		 {^ synt-roles dative} stop-kernel dots)))
	 ;; Said Ruth.
	 ((pattern
	   (dots start process dots
	     {^ synt-roles subject} dots
	     {^ synt-roles iobject} dots
	     {^ synt-roles object} dots
	     {^ synt-roles subj-comp} {^ synt-roles obj-comp} dots
	     {^ synt-roles by-obj} {^ synt-roles dative} stop-kernel dots))))))
     ;; ``I know,'' Ruth said.
     ((synt-roles ((object ((fronted #(under yes))))))
      (pattern
       (dots start {^ synt-roles object} {^ synt-roles subject} dots
	     process dots
	     {^ synt-roles iobject} dots
	     {^ synt-roles obj-comp} dots
	     {^ synt-roles by-obj} {^ synt-roles dative} stop-kernel dots)))
     ;; Peter said to Ruth that the letter was open.
     ((synt-roles ((object ((cat #(under clause))))
		   (obj-comp ((cat #(under pp))))))
      (pattern
       (dots start {^ synt-roles subject} dots
	     process dots
	     {^ synt-roles obj-comp} dots
	     {^ synt-roles object} dots stop-kernel dots)))
     ;; Ruth was told by Peter that the letter was open.
     ((synt-roles ((object ((cat #(under clause))))
		   (by-obj ((cat #(under pp))))))
      (pattern
       (dots start {^ synt-roles subject} dots
	     process dots
	     {^ synt-roles by-obj} dots
	     {^ synt-roles object} dots stop-kernel dots)))
     ((pattern
       (dots start {^ synt-roles subject} dots
	     process dots
	     {^ synt-roles iobject} dots
	     {^ synt-roles object} dots
	     {^ synt-roles subj-comp} {^ synt-roles obj-comp} dots
	     {^ synt-roles by-obj} {^ synt-roles dative} stop-kernel dots)))))

  (:! verb-phrase-ellipsis)

  ;; One alt for all: another one for a clause without them would lengthen the search
  (alt cleft-topic-inversion-parenthetical-and-tag
    (((control (not (or (needs-cleft path) (has-topic path) (inversion-kind path) (has-tag path)
			(has-parenthetical path) (has-correlation path) (has-raising path)))))
     ((control (or (needs-cleft path) (has-topic path) (inversion-kind path) (has-tag path)
		   (has-parenthetical path) (has-correlation path) (has-raising path)))
      (:! raising)
      (:! cleft)
      (:! topic)
      (:! correlation)
      (:! inversion)
      (:! parentheticals)
      (:! tag))))

  ;; Last: it fails for good if a focusing adverb cannot be said as the input asks
  (:! focusing))


;; ============================================================
;; AROUND THE CLAUSE
;; ============================================================
;; Interjection, response and addressee, as in SURGE 2.3 (Charles Callaway):
;; Oh, yes, Ruth, the letter is open.

(def-alt clause-frame
  (((interjection none)
    (response none)
    (addressee none))
   ((alt (((interjection given))
	  ((response given))
	  ((addressee given))))
    (:! interjection)
    (:! response)
    (:! addressee)
    (pattern (dots stop-header front-interjection response front-addressee dots start dots)))))

(def-alt interjection (:index interjection)
  (((interjection none))
   ((interjection given)
    (interjection
     ((cat ((alt (given phrase))))
      (alt emphatic (:index emphatic)
	(;; The linearizer starts a new sentence after !
	 ((emphatic #(under yes))
	  (punctuation ((after "!"))))
	 ((punctuation ((after ((alt (given ",")))))))))))
    (alt interjection-position
      (((control (member #@{^ interjection position} '(nil none front)))
	(front-interjection {^ interjection}))
       ;; Ruth slept, alas.
       ((control (eq #@{^ interjection position} 'end))
	(:! interjection-at-the-end))
       ;; Ruth, alas, slept.   See parentheticals
       ((control (member #@{^ interjection position} '(middle after-auxiliary)))))))))

(def-alt response (:index response)
  (((response none))
   ((response given)
    (control (member #@{^ response position} '(nil none front)))
    (response ((cat ((alt (given phrase))))
	       (punctuation ((after ((alt (given ",")))))))))))

(def-alt addressee (:index addressee)
  (((addressee none))
   ((addressee given)
    (addressee ((cat ((alt (given np))))))
    (alt addressee-position (:index (addressee position))
      (((addressee ((position #(under end))
		    (punctuation ((before ((alt (given ","))))))))
	(end-addressee {^ addressee}))
       ((addressee ((position front)
		    (punctuation ((after ((alt (given ","))))))))
	(front-addressee {^ addressee}))
       ;; This letter, Peter, is open.   See parentheticals
       ((control (member #@{^ addressee position} '(middle after-auxiliary)))))))))


;; ============================================================
;; ADVERBS OF THE VERB GROUP
;; ============================================================
;; pre-adverb      : Ruth probably has opened the letter.
;; adverb          : Ruth has already opened the letter.     (placed in the verb group)
;; internal-adverb : The letter has been carefully opened.   (placed in the verb group)
;; post-adverb     : Ruth looked carefully at the letter.
;; mid-adverbial   : Peter told Ruth yesterday that the letter was open.   (before the object)
;; They are adverbs, unless the input gives another category (after SURGE 2.3).

(def-conj adverbs
  (alt adverb (:index adverb)
    (((adverb none))
     ((adverb given)
      (adverb ((cat ((alt (given adv)))))))))
  (alt internal-adverb (:index internal-adverb)
    (((internal-adverb none))
     ((internal-adverb given)
      (internal-adverb ((cat ((alt (given adv)))))))))
  (alt pre-adverb (:index pre-adverb)
    (((pre-adverb none))
     ((pre-adverb given)
      (pre-adverb ((cat ((alt (given adv))))))
      (pattern (dots {^ synt-roles subject} dots pre-adverb process dots stop-kernel dots)))))
  (alt post-adverb (:index post-adverb)
    (((post-adverb none))
     ((post-adverb given)
      (post-adverb ((cat ((alt (given adv))))))
      (pattern (dots process dots post-adverb dots {^ synt-roles iobject} dots stop-kernel dots)))))
  (alt mid-adverbial (:index mid-adverbial)
    (((mid-adverbial none))
     ((mid-adverbial given)
      (mid-adverbial ((cat ((alt (given adv))))))
      (alt mid-adverbial-place
	(;; ``The letter is open,'' said Ruth yesterday.   ``The letter is open,'' Ruth told Peter yesterday.
	 ((synt-roles ((object ((fronted #(under yes))))))
	  (pattern (dots {^ synt-roles obj-comp} dots mid-adverbial dots stop-kernel dots)))
	 ;; Peter told Ruth yesterday that the letter was open.
	 ((pattern (dots process dots mid-adverbial {^ synt-roles object} dots stop-kernel dots)))))))))


;; Where is the particle?  (particle-position front) in the process puts it before the object,
;; as in SURGE 2.3.
(def-alt particle-position
  (:wait (({^ synt-roles object cat} given)))
  (;; ``The letter is open,'' pointed out Ruth.
   ((synt-roles ((object ((fronted #(under yes))))))
    (pattern (dots {^ synt-roles object} dots process particle dots stop-kernel dots)))
   ;; Ruth pointed out that the letter was open.
   ((synt-roles ((object ((cat #(under clause))))))
    (pattern (dots process dots particle dots {^ synt-roles object} dots stop-kernel dots)))
   ;; Ruth picked it up.
   ((synt-roles ((object ((cat #(under pronoun))))))
    (pattern (dots {^ synt-roles object} dots particle dots {^ synt-roles subj-comp} dots stop-kernel dots)))
   ;; Ruth put up with the letter.   The letter was put up with by Ruth.
   ((control (and (not #@{^ process particle-position})
		  (or (and #@{^ preposition-after-verb} (not (third-in-passive path)))
		      (subsume 'pp #@{^ synt-roles object cat}) (subsume 'pp #@{^ synt-roles iobject cat}))))
    (pattern (dots process particle dots {^ synt-roles iobject} dots {^ synt-roles object} dots stop-kernel dots)))
   ;; Ruth picked up the letter.
   ((process ((particle-position #(under front))))
    (pattern (dots process dots particle dots {^ synt-roles object} dots stop-kernel dots)))
   ;; Ruth picked the letter up.
   ((process ((particle-position end)))
    (pattern (dots {^ synt-roles object} dots particle dots {^ synt-roles subj-comp} dots stop-kernel dots)))))


;; ============================================================
;; VERB PHRASE ELLIPSIS
;; ============================================================
;; (verb-phrase-ellipsis yes): Ruth slept and Peter did too.   Ruth can sleep, but Peter can't.
;; Not said are the verb, its complements (also by Ruth), pred-modif, the particle, internal-adverb and post-adverb.
;; Said are the subject, the auxiliaries (do if there is none), to in an infinitive, the main verb be, the other
;; adverbs and circum:   Peter did on Monday.   Peter doesn't want to.   Ruth is tired and Peter is too.
;; So is the topic:   This letter, Ruth didn't.
;; It is never done if the input does not ask for it.

;; An alt for each path, which leaves the constituent out if there is one.  It can also be any: a phenomenon that
;; the input does not give (You don't think it).
;; (alt (((control (not (member #@{^ synt-roles object} '(nil none)))) (synt-roles ((object ((gap yes)))))) ...))
(defmacro def-left-out (name &rest paths)
  `(def-conj ,name
     ,@(mapcar #'(lambda (path)
		   (let ((given `(and (not (member (gdp *input* (absolute-path ',path path)) '(nil none)))
				       (not (still-said ',path path))))
			 (gap '((gap yes))))
		     (dolist (feature (reverse (path-l (path-cdr path))))
		       (setq gap `((,feature ,gap))))
		     `(alt (((control ,given) ,@gap)
			    ((control (not ,given)))))))
	       paths)))

(def-left-out verb-phrase-left-out
  {^ synt-roles object} {^ synt-roles iobject} {^ synt-roles subj-comp} {^ synt-roles obj-comp}
  {^ synt-roles dative} {^ synt-roles by-obj}
  {^ particle} {^ preposition-after-verb} {^ internal-adverb} {^ post-adverb}
  {^ pred-modif score} {^ pred-modif manner} {^ pred-modif means} {^ pred-modif instrument}
  {^ pred-modif comparison} {^ pred-modif matter} {^ pred-modif direction} {^ pred-modif distance}
  {^ pred-modif location} {^ pred-modif path} {^ pred-modif origin} {^ pred-modif destination}
  {^ pred-modif duration} {^ pred-modif time})

(def-alt verb-phrase-ellipsis (:index verb-phrase-ellipsis)
  (((verb-phrase-ellipsis no)
    (process ((verb-phrase-ellipsis no))))
   ((verb-phrase-ellipsis #(under yes))
    (alt ellipsis-mood
      (;; Peter seems to.   Peter is likely to.   See raising.lisp
       ((control (keeps-raising path))
	(process ((verb-phrase-ellipsis no)
		  (raised-verb ((verb-phrase-ellipsis yes))))))
       ;; Peter did.  Who did?
       ((control (and (not (keeps-raising path)) (eq (ellipsis-verb path) 'finite)))
	(process ((verb-phrase-ellipsis yes)))
	(process ((insistence yes)))
	(alt ellipsis-in-question
	  (((mood #(under interrogative))
	    (control (not (has-cleft path)))
	    ;; Who has on Monday? but not: Who's on Monday?
	    (fronted-aux ((formality formal))))
	   ((control (or (has-cleft path) (not (subsume 'interrogative #@{^ mood}))))))))
       ;; to
       ((control (and (not (keeps-raising path)) (eq (ellipsis-verb path) 'infinitive)))
	(process ((verb-phrase-ellipsis yes))))
       ;; Nothing stands for the verb in: opening the letter, open the letter (bare-infinitive).  See gr-modular.lisp
       ((control (and (not (keeps-raising path)) (null (ellipsis-verb path))))
	(ellipsis-refused yes)
	(ellipsis-refused none))))
    (:& verb-phrase-left-out))))


;; ============================================================
;; REFLEXIVE VERBS
;; ============================================================
;; (reflexive yes) in the process: the object is the reflexive pronoun of the subject (after SURGE 2.3).
;; Ruth hurt herself.  The participant can be left out in material and mental processes.

(def-alt reflexive-process (:index (process reflexive))
  (((process ((reflexive none))))
   ((process ((reflexive #(under no)))))
   ((process ((reflexive #(under yes))))
    (alt reflexive-role
      (((process ((type #(under material))))
	(partic ((affected ((cat personal-pronoun))))))
       ((process ((type #(under mental))))
	(partic ((phenomenon ((cat personal-pronoun))))))
       ((process ((type given))))))
    (synt-roles
     ((object ((cat personal-pronoun)
	       (case reflexive)
	       ;; Like the verb: I hurt myself.  Who hurt himself?
	       (person {^3 verb person})
	       (number {^3 verb number})
	       (gender {^2 subject gender})
	       (animate {^2 subject animate}))))))))



;; ============================================================
;; SUBCATEGORIZATION
;; ============================================================

(def-conj subcat
  (:! subject-subcat)
  (alt object-quoted
    (;; ``The letter is open,'' Ruth said.
     ((mood declarative)
      (synt-roles ((object ((quoted #(under yes))
			    (position #(under front))
			    (fronted yes)
			    (:& quotation))))))
     ;; Ruth said, ``The letter is open.''  Did Ruth say, ``The letter is open''?
     ((synt-roles ((object ((quoted #(under yes))
			    (fronted no)
			    (:& quotation))))))
     ((:! object-subcat))))
  (synt-roles ((subj-comp ((:! subj-comp-cat)))
               (obj-comp ((:! obj-comp-cat)))))
  (synt-roles ((:! dative-cat)
               (:! by-obj-cat)))
)


;; DIRECT SPEECH
;; (quoted yes) puts the object of the clause in quotation marks.  It is a clause of any mood
;; (declarative by default) or another constituent that is given.
;; In a statement (position front) puts it before the subject, and (verb-fronted yes) in the
;; main clause the verb before the subject:
;; Ruth said, ``The letter is open.''   ``The letter is open,'' said Ruth.   ``Is it open?'' Ruth asked.
;; If the words are interrupted (``The letter,'' said Ruth, ``is open.''), see cat utterance.

(def-conj quotation
  (cat ((alt (given clause))))
  (alt quotation-mood
    (((cat #(under clause))
      (mood ((alt (given declarative)))))
     ((cat given))))
  (alt quotation-start (:index fronted)
    (((fronted #(under yes))
      (punctuation ((before ((alt (given "``")))))))
     ((punctuation ((before ((alt (given ",``")))))))))
  (punctuation ((capitalize ((alt (given yes))))))
  ;; Question and exclamation marks belong to the words, commas and periods to the whole sentence.
  (alt quotation-end
    (((mood #(under interrogative))
      (punctuation ((after ((alt (given "?''")))))))
     ;; ``The letter is open, isn't it?'' Ruth asked.
     ((control (not (member #@{^ tag} '(nil none no))))
      (punctuation ((after ((alt (given "?''")))))))
     ((emphatic #(under yes))
      (punctuation ((after ((alt (given "!''")))))))
     ((fronted #(under yes))
      (punctuation ((after ((alt (given ",''")))))))
     ((punctuation ((after ((alt (given "''"))))))))))


;; The mood of a clause that is the subject, object or complement of another one, when nothing gives it,
;; neither the process above it (subject-clause, object-clause) nor the input (mood):
;; that, if the clause has a tense or a subject of its own    Peter believes that Ruth won.
;; an infinitive, if it has none or a controlled one          Peter tried to win.
(def-alt open-mood
  (((control (or #@{^ mood} (not (member #@{^ synt-funct} '(subject object subj-comp))))))
   ((control (and (not #@{^ mood}) (member #@{^ synt-funct} '(subject object subj-comp))))
    (alt own-subject
      (((controlled given)
	(mood infinitive))
       ((control (or #@{^ tense} #@{^ synt-roles subject cat} #@{^ synt-roles subject lex}))
	(mood bound-nominal))
       ((control (not (or #@{^ tense} #@{^ synt-roles subject cat} #@{^ synt-roles subject lex})))
	(mood infinitive)))))))


(def-alt subject-subcat
    (:index (synt-roles subject cat))
  (:wait (({^ synt-roles subject cat} given)))
  ;; Syntactic category of subject is compatible with verb?
  ;; This depends on particular verb, information we will get from the
  ;; lexicon. So far, we check whether subject-clause and object-clause
  ;; are ok.
  ;; SUBJECT CAT = NP, CLAUSE.
  (((synt-roles ((subject none))))
   ((synt-roles
     ((subject ((cat np)
                (syntax ((case ((alt (given subjective)))))))))))
   ((synt-roles ((subject ((cat #(under clause))))))
    (alt subject-clause (:index (process subject-clause))
         (:demo "For clausal subjects, what type of clause must be used?")
         (((process ((subject-clause #(under infinitive))))
           (synt-roles ((subject ((mood {^3 process subject-clause}))))))
          ((process ((subject-clause #(under present-participle))))
           (synt-roles ((subject ((mood {^3 process subject-clause}))))))
          ((process ((subject-clause #(under that))))
           (synt-roles ((subject ((mood bound-nominal))))))
          ;; The process does not say it: the clause does (mood), or it follows from its subject (open-mood)
          ((control (not #@{^ process subject-clause}))
           (alt subject-clause-mood
             (((control (not #@{^ synt-roles subject mood})))
              ((control #@{^ synt-roles subject mood})
               (synt-roles ((subject ((mood ((alt (infinitive present-participle bound-nominal)))))))))))))))
   ((synt-roles ((subject ((cat #(under list)))))))))


(def-alt object-subcat
    ;; OBJECT CAT = NP, CLAUSE, PP? (deal with?)
    (:index  (synt-roles object cat))
  (:wait (({^ synt-roles object cat} given)))
  (((synt-roles ((object none))))
   ;; An object is in the objective case, unless the input gives a case:
   ;; Peter hurt himself.  He lost his key and found hers.
   ;; (No alt inside object: it would wake up the np before it has a case.)
   ((synt-roles ((object ((cat np)
                          (case #(under object-case)))))))
   ((synt-roles ((object ((cat np)
                          (syntax ((case objective))))))))
   ((synt-roles ((object ((cat pp))))))
   ;; Ruth went home alone.
   ((synt-roles ((object ((cat #(under adv)))))))
   ((synt-roles ((object ((cat #(under clause))))))
    (alt object-clause (:index (process object-clause))
         (:demo "For clausal objects, what type of clause must be used?")
         (((process ((object-clause #(under infinitive))))
           (synt-roles ((object ((mood infinitive))))))
          ((process ((object-clause #(under present-participle))))
           (synt-roles ((object ((mood present-participle))))))
          ((process ((object-clause #(under that))))
           (synt-roles ((object ((mood bound-nominal))))))
          ((process ((object-clause #(under wh))))
           (synt-roles ((object ((mood wh))))))
          ;; The process does not say it: the clause does (mood), or it follows from its subject (open-mood)
          ((control (not #@{^ process object-clause}))
           (alt object-clause-mood
             (((control (not #@{^ synt-roles object mood})))
              ((control #@{^ synt-roles object mood})
               (synt-roles ((object ((mood ((alt (infinitive present-participle bound-nominal wh)))))))))))))))
   ((synt-roles ((object ((cat #(under list)))))))))


(def-alt subj-comp-cat
    ;; SUBJ-COMP CAT = NP, AP, PP, ADV,
    ;; + ADDRESS, DATE JR-11-21-92
    ;; + participles JR-1-30-93
    ;; + phrases JR-3-8-95
    ;; + clauses 28-12-26: The problem is that Ruth is tired.  The plan is to open the letter.
    (:index cat)
  (:wait cat)
  (none
   ((cat ap))
   ((cat #(under np)))
   ((cat #(under pp)))
   ((cat #(under clause)))
   ((cat #(under list)))
   ;; JR-1-30-93: added
   ((cat #(under verb))
    (ending ((alt (#(under past-participle)
                    #(under present-participle))))))
   ;; JR-11-21-92: added
   ((cat #(under address)))
   ((cat #(under date)))
   ((cat #(under phrase)))
   ((cat #(under adv)))))


(def-alt obj-comp-cat
    ;; OBJ-COMP CAT = NP, AP, PP, ADV,
    ;; + ADDRESS, DATE JR-11-21-92
    ;; + participles JR-1-30-93
    ;; + phrases JR-3-8-95
    ;; + clauses 28-12-26: Ruth made Peter open the letter.  (after SURGE 2.3)
    (:index cat)
  (:wait cat)
  (none
   ((cat ap))
   ((cat #(under np)))
   ((cat #(under pp)))
   ((cat #(under clause))
    (mood ((alt (given bare-infinitive)))))
   ((cat #(under list)))
   ;; JR-1-30-93: added
   ((cat #(under verb))
    (ending ((alt (#(under past-participle)
                    #(under present-participle))))))
   ;; JR-11-21-92:
   ((cat #(under address)))
   ((cat #(under date)))
   ((cat #(under phrase)))
   ((cat #(under adv)))))


(def-alt by-obj-cat
    ;; BY-OBJ CAT = PP, set prep
    (:wait (({^ by-obj cat} #(under pp))))
  (((by-obj none))
   ((by-obj given)
    (by-obj ((cat pp)
             (synt-funct by-obj)
             ;; Prep set in alt agentless
             (alt by-obj-object
	       (((np ((cat np))))
		;; Peter was surprised by her opening the letter / by what she said.
		((np ((cat #(under clause))
		      (mood ((alt (#(under wh-nominal) present-participle))))))))))))))


(def-alt dative-cat
  ;; DATIVE CAT = PP, set prep
    (:index (dative cat))
  (:wait (({^ dative cat} #(under pp))))
  (((dative none))
   ((dative given)
    (dative ((cat pp)
	     ({^ ^ process dative-prep} given)
	     (prep ((lex {^4 process dative-prep})))
	     (np ((cat np))))))
   ((dative ((cat pp)
	     (prep ((lex "to")))
	     (synt-funct dative)
	     (np ((cat np))))))))


;; ============================================================
(provide "clause")
;; ============================================================
