;;; -*- Mode:Lisp; Syntax:Common-Lisp; Package: -*-
;;; -----------------------------------------------------------------------
;;; File:         np.lisp
;;; Description:  Grammatical systems for NP
;;; Author:       Michael Elhadad & Jacques Robin
;;; Created:      19 Dec 1991
;;; Modified:     12 May 1992: allowed head of common to be an embedded NP.
;;;               19 Aug 1992: merged in expanded NP (JR).
;;;               24 Jan 1993: removed fsets from top-level nominal cats (JR)
;;;                            added adverbial functions to np-functions (JR)
;;;               23 Mar 1993: added qualifying PPs in measures (JR)
;;;               28 Jun 1993: added commas before restrictive quals. (ME)
;;;               05 Dec 1993: added , after restrictive quals. (ME)
;;;               06 Dec 1993: changed partitive to gap head of part when
;;;                            not specified. (ME)
;;;               21 Dec 1993: defined np-propagate. (ME)
;;;                5 Jul 1995: SURGE 2.2 VERSION
;;;                            - Added synt-funct qualifier to qualifiers
;;;                              to avoid confusion with main-clauses.
;;;                5 Nov 1995: moved person-name to special.l
;;;                            made address and date as np-types.
;;;               28 Dec 2026: SURGE 2.4 VERSION
;;;                            - The verb agrees with measures and partitives
;;;                            - After SURGE 2.3 (Charles Callaway): names with
;;;                              describer, classifier, qualifier and possessor;
;;;                              adverb before the determiner; more categories of
;;;                              qualifiers and classifiers; 's at the end of the
;;;                              phrase
;;;                            - A pronoun waits for the gender and number of the
;;;                              constituent whose index it shares
;;;                            - The same for conjunctions, partitives and measures
;;;                              (index-agreement)
;;;                            - Its own number, person and gender come before those
;;;                              of the index: the team ... they.  An index of a role
;;;                              that the clause does not have is not used
;;;                              (pronoun-index, pronoun-gender)
;;;                            - I who am tired.  What is asked about needs no noun
;;;                              or name
;;;                            - Partitives and trivial-propers can be conjoined
;;;               29 Dec 2026: - Which letter, whose letter, how many letters, which
;;;                              of the letters (question-word)
;;;                            - Few letters, most of them: plural by default
;;;                            - A possessor, distance, cardinal or ordinal that
;;;                              cannot be said is not left out: the phrase fails.
;;;                              Only (determiner none) leaves out the determiner
;;;                            - Some of the letters, also with (definite no)
;;;                              (determiner-definite)
;;;                            - Several of these letters, not: a lot of of these
;;;                              letters
;;;                            - With (cat np) a noun is never read as a pronoun
;;;                            - An adverb in the determiner: practically every
;;;                              ship (np-adverb-of-determiner)
;;;                            - Whichever nurse's letter (ever-inside)
;;;                            - One of them, the rest of us, most of Paris: the
;;;                              whole of a partitive can be a pronoun or a name
;;;                            - Only two of the letters (np-adverb)
;;;                            - Some, any or either of my letters
;;;                              (determiner-selective)
;;;                            - Most of the letter: a part of one thing is not
;;;                              counted (determiner-countable)
;;;                            - A focusing adverb before or after all the rest
;;;                              (see focusing.lisp)
;;;               30 Dec 2026: - The king and old queen (described-noun)
;;;                            - The qualifier is also for conjunctions
;;;                              (qualifier-itself)
;;;                            - I, who am tired, slept (noun-person)
;;;                            - No 's after a comma: Ruth, who is tired,'s sister
;;;                              (qualifier-before-s)
;;;                            - A very tired nurse: a describer without a category can be
;;;                              a phrase
;;; -----------------------------------------------------------------------
;;; FUF - a functional unification-based text generation system. (Ver. 5.4)
;;;
;;; Copyright (c) 1987-2027 by Michael Elhadad.
;;;
;;; Released under the MIT License. See the file LICENSE.
;;; -----------------------------------------------------------------------

(in-package "FUG5")

(def-conj trivial-proper
  ;; A branch of the grammar for proper nouns that are already lexicalized
  ;; and do not want any of the expensive np processing.
  ;; ***** Do defaults for number and other features...
  (cat #(under trivial-proper))
  (complex none)
  (pattern (focusing-adverb head focusing-after))
  (head ((lex {^2 lex})
	 (cat noun))))


;; What a pronoun takes from the constituent whose index it has:
;; Ruth and Peter opened their letter.  Two of the nurses opened their letter.
;; In a simple-np it is a part of np-propagate.
(def-conj index-agreement
  (index ((number {^2 number})
	  (person {^2 person})
	  (gender {^2 gender})
	  (animate {^2 animate})))
  (semantics ((index ((number {^3 number})
		      (person {^3 person})
		      (gender {^3 gender})
		      (animate {^3 animate}))))))


;; What a pronoun has in common with the constituent whose index it has: number, person and gender.
;; What the pronoun says itself counts, and does not change the other constituent:
;; The team lost their game, with (number plural) in the pronoun.  The dog opened its mouth.
;; If the path of the index leads to a role that the clause does not have, only the pronoun counts.
(def-alt pronoun-index
  (((control (eq (shared-index path) 'index))
    (semantics ((index {^2 index})))
    (:& pronoun-agreement))
   ((control (eq (shared-index path) 'semantics))
    (index {^ semantics index})
    (:& pronoun-agreement))
   ((control (null (shared-index path))))))

(def-conj pronoun-agreement
  (alt pronoun-number
    (((control #@{^ number}))
     ((control (not #@{^ number}))
      (index ((number {^2 number}))))))
  (alt pronoun-person
    (((control #@{^ person}))
     ((control (not #@{^ person}))
      (index ((person {^2 person}))))))
  (alt pronoun-animate
    (((control (agrees 'animate path))
      (index ((animate {^2 animate}))))
     ((control (not (agrees 'animate path))))))
  (alt pronoun-agrees-in-gender
    (((control (agrees 'gender path))
      (index ((gender {^2 gender}))))
     ((control (not (agrees 'gender path)))))))


;; List of synt-funct that an NP can fill - except classifier!
(def-alt np-functions
  (head
   #(under subject)
   #(under object)
   #(under subj-comp)
   #(under iobject)
   #(under dative)
   #(under obj-comp)
   #(under by-obj)
   #(under pred-adjunct)
   #(under sent-adjunct)
   #(under disjunct)))


(def-conj partitive
  ;; A sort of NP of the form: a cup of tea, 12 of 13 3 point shots.
  ;; Constituents are: part, part-of, prep, total
  (cat #(under partitive))
  (complex none)
  (pattern (focusing-adverb adverb all part prep part-of focusing-after))
  ;; only two of them, almost all of the letters
  (:! np-adverb)
;;  (fset (all total part prep part-of
;;	     cat pattern sss synt-funct syntax clause-level semantics))
  (alt all-partitive (:index all)
    (((all none)
      (total none))
     ((total +)
      (all ((cat phrase) (lex "all"))))))
  (prep ((cat prep) (opt ((lex "of")))))
  (part ((alt part-cat (:index cat)
	   (((cat cardinal))
	    ((cat compound-cardinal))
	    ((cat ordinal))
	    ((cat compound-ordinal))
	    ((cat common)
	     ;; Default head is the gap of the head of part-of
	     (alt (((head given))
		   ((lex given))
		   ;; Several of these letters, not: a lot of of these letters
		   ((partitive no)
		    (head ((lex {^3 part-of head lex}) (gap yes)))))))
	    ((cat measure))
	    ((cat fraction))))))
  (part-of ((alt part-of-cat (:index cat)
	      (((cat common))
	       ((cat measure))
	       ;; most of Paris, one of Ruth and Peter
	       ((cat #(under proper)))
	       ;; one of them, the rest of us, some of this
	       ((cat #(under pronoun))
		(syntax ((case objective))))))))
  (synt-funct ((:! np-functions)))
  ;; Number agreement for partitive: all of <plural>
  (opt ((total #(under +))
	(part ((value given)
	       (control (and (numberp #@{^ value})
			     (/= #@{^ value} 1)))))
	(part-of ((cat ((alt (#(under common) #(under measure)))))
		  (number plural)))))
  (:! ever-inside)
  ;; The verb agrees with the number of the partitive: that of the part (two of the letters are open,
  ;; a cup of tea is ready), but after a fraction or a percentage that of the whole
  ;; (23% of the letters are open, half of the sugar is here).
  (alt partitive-number
    (((number given))
     ((part ((cat fraction)))
      (number {^ part-of number}))
     ((part ((percent given)))
      (number {^ part-of number}))
     ((number {^ part number}))))
  (:& index-agreement)
  )


(def-conj measure
  (cat #(under measure))
  (complex none)
  (quantity ((alt quantity-type (((cat cardinal))
				 ((cat compound-cardinal))
				 ((cat ordinal))
				 ((cat compound-ordinal))
				 ((cat fraction))))))
  (unit ((alt (((cat noun))
	       ((cat noun-compound))))))

  ;; dots added 4/24/93 to allow split quantity constituent,
  ;; e.g., 2 games in a row at home
  (alt (((qualifier none)
	 (pattern (focusing-adverb quantity unit dots focusing-after)))
	((qualifier ((cat pp) (synt-funct qualifier)))
	 (pattern (focusing-adverb quantity unit dots qualifier focusing-after)))))


  ;; The verb agrees with the number of the measure, which is that of the
  ;; quantity: "20 points were scored".
  ;; For one amount, give (number singular): "3 kilometers is a long way".
  (alt measure-number
    (((number given))
     ((number {^ quantity number}))))
  (:& index-agreement)

  ;; Measure used as a classifier does not put an s on unit
  (alt measure-unit-number
    (((synt-funct ((:! np-functions)))
      (unit ((number {^2 quantity number}))))
     ((synt-funct #(under classifier))
      (unit ((number singular))))))
  )


;; A noun in the head with a describer or a classifier of its own, for one of several nouns: the king and old queen
(def-conj described-noun
  (pattern (describer classifier noun))
  (alt own-describer
    (((control (not #@{^ describer})))
     ((control #@{^ describer})
      (describer ((cat #(external describer-by-default))
		  (cat ((alt (given adj))))
		  (synt-funct describer))))))
  (alt own-classifier
    (((control (not #@{^ classifier})))
     ((control #@{^ classifier})
      (classifier ((cat ((alt (given noun))))
		   (synt-funct classifier))))))
  (noun ((cat noun)
	 (lex {^2 lex})
	 (number {^2 number}))))


;; Recursively embedded noun compounds
;; Example: "The pleasant (((house property) tax) office) furniture)"
;; (Quirk p.919)
;; This only appears as an NP-head or classifier, not as a whole NP.
(def-conj noun-compound
  (cat #(under noun-compound))
;;  (fset (cat pattern sss number classifier head synt-funct))
  (pattern (classifier head))
  (classifier ((synt-funct classifier)
	       (alt (((cat noun))
		     ((cat verb)
		      (ending ((alt (present-participle past-participle)))))
		     ((cat adj))
		     ((cat ap))
		     ((cat measure))
		     ((cat list))
		     ((cat noun-compound))))))
  (head
   ((alt (((cat noun)
	   (number {^2 number}))
	  ((cat noun-compound)
	   (number {^2 number}))))))
  )


;; Propagate all top-level features in an NP under their appropriate group
;; syntax, semantics, reference and head.
(def-conj np-propagate
  %TRACE-OFF%
  (syntax ((fset (animate gender case definite person partitive
			  number a-an distance countable))
	   (animate {^2 animate})
	   (number {^2 number})
	   (gender {^2 gender})
	   (case   {^2 case})
	   (person {^2 person})
	   (definite {^2 definite})
	   (a-an {^2 a-an})
	   (partitive {^2 partitive})
	   (distance {^2 distance})
	   (countable {^2 countable})))
  ;; JR-11-15-92: \
  ;; allowed index at the top-level and then copied it under semantics
  ;; This saves 24 characters per co-reference pointer, making them to fit on a
  ;; single line, e.g.
  ;; ((circum ((partic ((processor ((index {^5 partic processor index}))))))))
  ;; instead of
  ;; ((circum ((partic ((processor ((semantics ((index {^5 partic processor
  ;; semantics index}))))
  (alt np-index
    (((control (not (anaphoric #@{^})))
      (index ((fset (concept animate gender person number reference-number
		     denotation countable))
	      (concept {^2 concept})
	      (animate {^2 animate})
	      (number {^2 number})
	      (gender {^2 gender})
	      (person {^2 person})
	      (denotation {^2 denotation})
	      (reference-number {^2 reference-number})
	      (countable {^2 countable})))
      (semantics ((index ((fset (concept animate gender person number
					 reference-number denotation
					 countable))
			  (concept {^3 concept})
			  (animate {^3 animate})
			  (number {^3 number})
			  (gender {^3 gender})
			  (person {^3 person})
			  (denotation {^3 denotation})
			  (reference-number {^3 reference-number})
			  (countable {^3 countable}))))))
     ((control (anaphoric #@{^}))
      (:! pronoun-index))))
  (semantics ((fset (index describer qualifier classifier))
	      (describer {^2 describer})
	      (qualifier {^2 qualifier})
	      (classifier {^2 classifier})))
  (reference ((fset (reference-type total selective possessive interrogative
                     distance quantitative exact orientation evaluative status
                     reference-polarity degree comparative superlative
                     evaluation))
	      (reference-type {^2 reference-type})
              (reference-polarity {^2 reference-polarity})
	      (status {^2 status})
	      (degree {^2 degree})
	      (total {^2 total})
	      (selective {^2 selective})
	      (possessive {^2 possessive})
	      (interrogative {^2 interrogative})
	      (distance {^2 distance})
	      (quantitative {^2 quantitative})
	      (exact {^2 exact})
	      (comparative {^2 comparative})
	      (superlative {^2 superlative})
	      (evaluation {^2 evaluation})
	      (orientation {^2 orientation})
	      (evaluative {^2 evaluative})))
  %TRACE-ON%
  (head ((lex {^2 lex}))))

;; If we have reason to believe a det is needed - propagate
(def-alt np-determiner
    ;; Distance is not always propagated to determiner
    ;; If lex is already specified, don't do anything.
    (((determiner ((lex given)))
      (cset ((- determiner))))
     ((determiner ((cat det)
                   %TRACE-OFF%
                   (countable {^2 syntax countable})
                   (number    {^2 syntax number})
                   (quantitative {^2 reference quantitative})
                   (reference-type {^2 reference reference-type})
                   (reference-polarity {^2 reference reference-polarity})
                   (status {^2 reference status})
                   (degree {^2 reference degree})
                   (exact {^2 reference exact})
                   (comparative {^2 reference comparative})
                   (superlative {^2 reference superlative})
                   (evaluative {^2 reference evaluative})
                   (evaluation {^2 reference evaluation})
                   (total     {^2 reference total})
                   (possessive {^2 reference possessive})
                   (orientation {^2 reference orientation})
                   (head-denotation {^2 semantics index denotation})
                   (reference-number {^2 semantics index reference-number})
                   (partitive {^2 partitive})
                   %TRACE-ON%
                   ))
      (:! determiner-definite)
      (:! determiner-selective)
      (:! determiner-countable)
      (:! question-word))
     ;; Only if the input has (determiner none): a determiner that does not unify is not left out
     ((control (eq #@{^ determiner} 'none))
      (determiner none))))


;; The determiner is definite like the noun phrase, but always after of: some of the letters, enough of my
;; letters.
(def-alt determiner-definite
  (((control (definite-after-of path))
    (determiner ((definite yes))))
   ((control (not (definite-after-of path)))
    (determiner ((definite {^2 syntax definite}))))))


;; Some letters, any letter; but some of the letters, any of them, either of my letters
(def-alt determiner-selective
  (((control (not (partial-of path)))
    (determiner ((selective {^2 reference selective}))))
   ((control (partial-of path))
    (determiner ((selective none)
		 (pre-det ((type partial))))))))

;; A part of one thing is not counted: most of the letter, little of it
(def-alt determiner-countable
  (((control (not (part-of-one path))))
   ((control (part-of-one path))
    (countable no))))


;; What asks in a noun phrase with (interrogative yes)?
(def-alt question-word
  (;; which letter, whose letter
   ((control (member (question-word (leads-to '{^} path)) '(nil determiner)))
    (determiner ((interrogative {^2 reference interrogative})
		 (wh-ever {^2 wh-ever}))))
   ;; how many letters, how much of the butter
   ((control (eq (question-word (leads-to '{^} path)) 'quantifier))
    (alt how-many-or-much
      (;; how many letters, how many of them
       ((control (not (one-or-mass path)))
	(countable yes)
	(number plural))
       ;; how much butter, how much of it, how much of the letter
       ((control (one-or-mass path))
	(countable no))))
    (determiner ((interrogative no)
		 (wh-ever {^2 wh-ever})
		 (quantitative yes)
		 (exact no)
		 (quantifier ((interrogative yes))))))
   ;; which of the letters, which of them: of several things, not of the butter
   ((control (eq (question-word (leads-to '{^} path)) 'pre-det))
    (countable yes)
    (number plural)
    (determiner ((interrogative no)
		 (wh-ever {^2 wh-ever})
		 (pre-det ((type question))))))))


;; In a wh-ever-nominal, ever goes to the part that asks (for the phrase itself see wh-ever in the determiner):
;; whichever nurse's letter, the letter of whichever nurse, whichever two of my letters, two of whichever letters
(def-alt ever-inside (:index wh-ever)
  (((wh-ever none))
   ((wh-ever #(under yes))
    (alt ever-in-part
      (((control (null (asking-part (leads-to '{^} path)))))
       ((control (eq (asking-part (leads-to '{^} path)) 'possessor))
	(possessor ((wh-ever yes))))
       ((control (eq (asking-part (leads-to '{^} path)) 'part))
	(part ((wh-ever yes))))
       ((control (eq (asking-part (leads-to '{^} path)) 'part-of))
	(part-of ((wh-ever yes))))
       ((control (eq (asking-part (leads-to '{^} path)) 'qualifier))
	(qualifier ((np ((wh-ever yes)))))))))))


;; An adverb before everything else: only Ruth, almost all the letters, not one of them
(def-alt np-adverb (:index adverb)
  (((adverb none))
   ((adverb given)
    (adverb ((cat ((alt (given adv)))))))))


;; BRANCH FOR SIMPLE-NP AND ITS SPECIALIZATIONS
(def-conj simple-np
  ;; Prototypical sequence: determiner modifiers head qualifiers
  ;; determiner = (pre-determiner determiner ordinal cardinal)
  ;; modifiers  = (describer classifier)
  ;; qualifiers = (restrictive non-restrictive possessive-marker)
  ;; We expect in the input at the top-level constituents:
  ;; - definite yes/no (default is yes).
  ;; - a lex that will be interpreted as the lex of the head.
  ;; - describer: an embedded list of describers.
  ;; - classifier: an embedded list of classifiers.
  ;; - qualifiers: an embedded list of qualifiers.
  ;; - adverb: before everything else: only Ruth, almost all the letters, not every letter.

  (cat #(under np))
  (complex none)
  ;; GENERAL NP =================================================
  ;; General structure: head, syntax, semantics, determiner.
  (pattern (focusing-adverb adverb dots head dots focusing-after))
  (generic-cat np)
  ;; practically every ship, with the adverb in the determiner
  (alt np-adverb-of-determiner
    (((control (consp #@{^ determiner adverb}))
      (adverb {^ determiner adverb}))
     ((control (not (consp #@{^ determiner adverb}))))))
  (:! np-adverb)

  (:& np-propagate)

  (:! np-type)

  (:& np-number)

  (:& np-pre-det)

  ;; DETERMINER
  ;; If possible propagate distance to determiner
  (alt det-distance
    (((determiner none))
     ((determiner ((distance {^2 syntax distance}))))))
  ;; Check if possessor is defined here - it becomes the determiner
  (alt possessor (:index possessor)
    (((possessor given)
      (possessive yes)
      (alt possessor-definite
	(((control (definite-after-of path)))
	 ((control (not (definite-after-of path)))
	  (definite yes))))
      ;; It is not displaced alone: Whose letter did Ruth open?  The scope is the letter.
      (control (not (subsume 'yes #@{^ possessor gap})))
      (possessor ((syntax ((case possessive)))))
      (alt det-possessor
	(((determiner none))
	 ((determiner ((possessor {^2 possessor})
		       (possessive yes)))))))
     ((possessor none)
      (possessive no))
     ((possessor nil)
      (cset ((- possessor)))
      (possessive #(under yes)))))

  (semantics ((:! describer)))

  (semantics ((:! classifier)))

  (semantics ((:! qualifier)))

  (:! ever-inside)

  (:! np-case))



(def-alt np-type (:index cat)
  (:demo "Is this a common noun, a pronoun or a proper noun?")

  ;; COMMON NOUNS -------------------------------------------
  (((cat common)
    (np-type common)
    ;; @@@TODO: Check that common is not specified
    (alt common-determiner
	 (((gap given)
	   (control (not (in-front '{^} path)))
	   (determiner none))
          ((determiner ((head-cat common)))
           (:! np-determiner)
	   (pattern (focusing-adverb adverb determiner dots)))
	  ((control (eq #@{^ determiner} 'none))
	   (determiner none))))
    (alt np-head
     (;; A displaced noun phrase needs no noun:
      ;; What did Ruth open?  (affected ((cat common) (animate no)))
      ;; How many did she open?  How much did she eat?
      ((gap given)
       (control (not (has-noun (leads-to '{^} path))))
       (head ((gap yes)))
       (cset ((- head))))
      ((head ((cat np-head)
              (synt-funct head)
              (a-an {^2 syntax a-an})
              ;; Single head nor conjunction of nouns?
              (alt common-head (:index cat)
                   (((lex given)
                     (cat noun)
                     ;; these only accepted by morphology.
                     ;; (fset (cat generic-cat lex number a-an feature semr kind))
                     (number {^2 syntax number})
                     )
                    ((gap given))
                    ;; For measure and partitive, no agreement number head/np
                    ;; Allow for "a season high 27 points."
                    ;; Allow for "a season high 47 of 53 free throws."
                    ;; Allow for "Six assignments IS a lot."
                    ((cat #(under measure))
                     ({^}
                      ((alt measure-head-det
                            (:demo "Does an NP with a measure as head take a det?")
                            (((classifier given)
                              (determiner ((head-cat common))))
                             ((classifier none)
                              (possessor given)
                              (determiner ((head-cat common))))
                             ((classifier none)
                              (possessor none)
                              (determiner none)))))))
                    ((cat #(under partitive)))
                    ((cat #(under noun-compound))
                     (number {^2 syntax number}))
                    ((complex given)
                     ;; to make morphology understand this is not a
                     ;; simple noun.
                     (cat np-head)
                     (number {^2 syntax number})
                     (common ((cat noun)))))))))))
       
    (:! noun-person)
    (alt definite (:wait definite)
      (((definite yes))
       ((definite #(under no)))))
    (countable ((alt (yes #(under no))))))


   ;; With (cat np) a noun is always common, and the name of a person or a team proper.  If the determiner of the
   ;; noun cannot be said, the phrase fails: it is not a pronoun.

   ;; PRONOUNS ------------------------------------------------
   ((control (or (subsume 'pronoun #@{^ cat}) (not (has-noun (leads-to '{^} path)))))
    (cat pronoun)
    (np-type pronoun)
    ;; pronouns allow no classifier.
    ;; all except quantified have no describer.
    ;; can have qualifiers
    (semantics ((classifier none)))
    ;; Check whether any feature indicating possible det is specified
    (:! det-given)
    (alt pronoun-determiner
	(((determiner-given no)
          (determiner none))
         ((determiner-given yes)
          (:! np-determiner)
          (determiner ((head-cat pronoun)))
	  (pattern (focusing-adverb adverb determiner head dots)))
	 ;; No number, quantifier or word like other is left out: two of them is (cat partitive)
	 ((control (not (needs-words (leads-to '{^} path))))
	  (determiner none)
	  (pattern (focusing-adverb adverb head dots)))))
    (cset ((- head)))        ;; do not recurse on head
    (head ((cat pronoun)     ;; known to morphology plus its args.
	   ;; (fset (cat pronoun-type case gender animate feature semr kind
	   ;;        syntax lex number distance person restrictive))
           %TRACE-OFF%
	   (gender {^2 syntax gender})
	   (number {^2 syntax number})
	   (animate {^2 syntax animate})
	   (pronoun-type {^2 pronoun-type})
	   (distance {^2 syntax distance})
	   (person {^2 syntax person})
	   (restrictive {^2 restrictive})
           %TRACE-ON%
           ))
    ;; can have determiner put after head: they all, them all.
    ;; Check in determiner.l how the new order is enforced.
    ;; (pattern (determiner head dots))
    (:! pronoun-type)
    ;; Case: subjective, objective, possessive (hers), possessive-determiner
    ;; (her opening the letter), reflexive
    (syntax
     ((alt pronoun-case
	  (:demo "Is the pronoun subject, object, possessive ~
                            or reflexive?")
	(((case subjective))
	 ((case given)
	  (case ((alt (objective possessive reflexive)))))))))
    ;; Propagate case from np to head only if not partitive
    (syntax
     ((alt partitive-case (:index partitive) (:wait partitive)
	(((partitive no)
	  (case {^2 head case}))
	 ((partitive yes)
	  ({^ head case} objective)))))))


   ;; PROPER NOUNS -------------------------------------------
   ((control (or (subsume 'proper #@{^ cat}) (subsume 'name #@{^ head cat}) (not (has-noun (leads-to '{^} path)))))
    (cat proper)
    (np-type proper)
    ;; No is for names used like common nouns: every Monday, another Ruth  (after SURGE 2.3)
    (:! noun-person)
    (alt proper-definite
      (((syntax ((definite yes))))
       ((syntax ((definite #(under no))))
	(countable ((alt (yes #(under no))))))))
    (alt proper-name
      (;; A displaced name need not be given either (see np-head above):
       ;; Whom did Ruth see?  (affected ((cat proper) (animate yes)))
       ((gap given)
	(control (not (has-noun (leads-to '{^} path))))
	(cset ((- head))))
       ((:! proper-type)))))))



;; The person of a noun phrase with a noun.  In a relative clause, what the pronoun stands for has the person
;; of the phrase with the clause:   I, who am tired, slept.   Sam and I, who are tired, slept.
(def-alt noun-person
  (((control (not (person-of-pronoun (leads-to '{^} path))))
    (person third))
   ((control (person-of-pronoun (leads-to '{^} path)))
    (animate yes))))


(def-alt pronoun-type
  (:index cat)
  (:demo "Is this a personal, demonstrative, question or quantified pronoun?")
  ;; Pronoun-type: personal, demonstrative, question, quantified
  (((cat personal-pronoun)
    (np-type personal-pronoun)
    ;; little of it: of what is known
    (syntax ((definite ((alt (given yes))))))
    ;; are gender and person specific, default is third neuter.
    ;; If the pronoun refers to another constituent, wait for it:
    ;; The letter was opened by Ruth because she was tired.
    (head ((pronoun-type personal)))  ;; arg to morph.
    (syntax
     ((alt (:index person) (:wait person)
	  (((person third))
	   ((person #(under first)) (animate yes))
	   ((person #(under second)) (animate yes))))
      (alt pronoun-gender-when
	(((control (not (coreferent #@{^2})))
	  (:! pronoun-gender))
	 ((control (coreferent #@{^2}))
	  (alt pronoun-gender-shared (:wait gender)
	    (((:! pronoun-gender)))))))))
    (semantics ((describer none))))
   ((cat demonstrative-pronoun)
    (np-type demonstrative-pronoun)
    (head ((pronoun-type demonstrative)))
    ;; distance does not propagate to determiner in this case
    (determiner ((distance none)))
    (syntax ((definite yes)
	     (person third)
	     (distance ((alt (far #(under near)))))))
    (semantics ((describer none))))
   ((cat relative-pronoun)
    (np-type relative-pronoun)
    (determiner ((distance none)))
    (head ((pronoun-type relative)))
    ;; I who am tired
    (syntax ((alt relative-person
		  (((person third))
		   ((person given) (animate yes)))))))
   ((cat question-pronoun)
    (np-type question-pronoun)
    (determiner ((distance none)))
    (head ((pronoun-type question)))
    ;; The person is given if it is that of the constituent asked about:
    ;; I opened the letter.  Who opened the letter?
    (syntax ((alt question-person
		  (((person third))
		   ((person given) (animate yes))))))
    (semantics ((describer none))))
   ;; - describers come after head: "something green"
   ((cat quantified-pronoun)
    (np-type quantified-pronoun)
    (head ((pronoun-type quantified)))
    (syntax ((person third) (definite no)))
    (alt (((semantics ((describer none))))
	  ((semantics ((describer given)))
	   (pattern (focusing-adverb adverb head describer dots))))))
   ))


(def-alt pronoun-gender
  (;; The gender decides, whatever animate says: The dog (animate yes) opened its mouth (gender neuter).
   ((control (and #@{^ gender} #@{^ animate})))
   ((control (not (and #@{^ gender} #@{^ animate})))
    (alt gender (:index gender)
      (((gender neuter) (animate no))
       ((gender masculine) (animate yes))
       ((gender #(under feminine)) (animate yes)))))))


(def-alt proper-type (:index cat)
  (((cat basic-proper)
    ;; Describer, classifier and qualifier are after SURGE 2.3:
    ;; the famous Shannon Hotel, my old Ruth, Ruth of England.
    ;; Ruth, who opened the letter, is tired, but the Ruth who opened it is not:
    ;; after a name a clause does not restrict, if nothing else is given.
    (alt basic-proper-qualifier
	(((qualifier none))
	 ((qualifier ((cat #(under clause))
		      (restrictive #(under yes))))
	  (denotation article-thing))
	 ((qualifier ((cat #(under clause))
		      (restrictive no))))
	 ((qualifier given))))
    (alt basic-proper-determiner
	(;; Ruth, Ruth of England, but:
	 ;; the Smiths, the old Ruth, my Ruth, this Ruth, a Ruth
	 ((determiner none)
	  (interrogative ((alt (none no))))
	  ;; most of Paris, all of Paris
	  (control (not (needs-words (leads-to '{^} path))))
          (number singular)
          (denotation none)
	  (syntax ((definite yes)))
	  (describer none)
	  (possessor none)
	  (distance none)
	  (total none)
	  (status none)
	  (ordinal none)
	  (cardinal none))
	((determiner ((head-cat proper)
		      (alt basic-proper-describer
			   (;; the old Ruth, the same Ruth, the second Ruth
			    (({^ describer} none)
			     ({^ status} none)
			     ({^ ordinal} none)
			     (head-describer no))
			    ((head-describer yes))))))
         (:! np-determiner)
         (pattern (focusing-adverb adverb determiner dots head dots)))
	;; ancient Rome: with a describer the determiner must be refused
	((determiner none)
	 (describer given))))
    (head ((cat noun)
	   (lex given)
	   ;; Only the ones accepted by morphology + the generic
	   ;; (fset (cat generic-cat lex number a-an feature semr kind))
	   (number {^2 syntax number})
	   (a-an {^2 syntax a-an}))))

   ((cat compound-proper)
    (classifier none)
    (head ((alt compound-proper-cat (((cat #(under person-name)))
				     ((cat #(under team-name)))))
	   (number {^2 number})))

    ;; note: valid here because the only two name types currently covered
    ;; - person-name and team-name - are both animate
    (animate yes)

    ;; plural requires determiner
    (alt (((number singular))
          ((number plural) (determiner-given yes))))
    ;; describer requires determiner
    (alt (((describer given) (determiner-given yes))
          ((describer none))))
    (:! det-given)

    (alt compound-proper-determiner
	(((determiner-given yes)
          (:! np-determiner)
          (determiner ((head-cat proper)
		       (alt compound-proper-head-premod
			   ((({^ describer} none)
			     (head-describer no))
			    ((head-describer yes))))))
	  (pattern (focusing-adverb adverb determiner describer head qualifier focusing-after)))

	 ((determiner-given no)
          (determiner none)
	  (pattern (focusing-adverb adverb describer head qualifier focusing-after)))))

    ;; A clause, or another category that is given: Dr. Ruth Smith of London  (after SURGE 2.3)
    (alt (((qualifier given)
	   (qualifier ((cat ((alt (given clause))))
		       (synt-funct qualifier))))
	  ((qualifier none)))))))



(def-conj np-number
  ;; Handle number, cardinal and ordinal for NPs
  ;; Only add cardinal to determiner if det is not none
  (alt det-cardinal
    (((cardinal none))
     ((determiner none))
     ((cardinal given)
      (determiner ((cardinal {^2 cardinal}))))))

  ;; Only add ordinal to determiner if det is not none
  (alt det-ordinal
    (((ordinal none))
     ((determiner none))
     ((ordinal given)
      (determiner ((ordinal {^2 ordinal}))))))

  ;; If cardinal is given, use its value to determine number.
  (alt number
       (((cardinal given)
         (alt cardinal-number ;; (:wait {^ cardinal value})
              (((cardinal ((value given)))
                (control (and (numberp #@{^ cardinal value})
                              (= #@{^ cardinal value} 1)))
                (syntax ((number singular))))
               ((cardinal ((numeral ((value given)))))
                (control (and (numberp #@{^ cardinal numeral value})
                              (= #@{^ cardinal numeral value} 1)))
                (syntax ((number singular))))

               ;; two or three letters, ten to 15 letters
               ((cardinal ((complex given)))
                (syntax ((number plural))))

               ;; any other number is plural
               ((cardinal ((value given)))
                (control (numberp #@{^ cardinal value}))
                (syntax ((number plural))))
               ((cardinal ((numeral ((value given)))))
                (control (numberp #@{^ cardinal numeral value}))
                (syntax ((number plural)))))))

        ;; The letter was opened by the girls because they were tired.
        ;; The letter was opened by the girls to please Ruth.
        ;; Ruth and Peter hurt themselves.
        ((control (and (coreferent #@{^}) (not #@{^ number})
		       (or (subsume 'personal-pronoun #@{^ cat}) (subsume 'yes #@{^ gap}))))
         (alt number-shared (:wait number)
           (((number singular))
            ((number #(under plural))))))
        ;; few letters, most of the letters
        ((control (counts-several path))
         (syntax ((number plural))))
        ((control (not (counts-several path)))
         (syntax ((number singular))))
        ((syntax ((number #(under dual)))))
        ((syntax ((number #(under plural))))))))


(def-conj np-pre-det
  ;; Deal with fraction and multiplier
  (alt fraction (:index fraction)
    (((fraction none))
     ((fraction given)
      (determiner ((pre-det ((type fraction)))
		   (pre-det {^2 fraction}))))))
  (alt multiplier (:index multiplier)
    (((multiplier none))
     ((multiplier given)
      (determiner ((pre-det ((type multiplier)))
		   (pre-det {^2 multiplier})))))))


(def-alt describer
  (:demo "Are there describers?")
  ;; Under NP (semantics x)
  ;; ***** "Soon to be released book" "man eating tiger"
  (((describer none))
   ((describer given)
    ({^ pattern} (dots describer dots head dots))
    (describer
     ((synt-funct describer)
      (cat #(external describer-by-default))
      (alt describer-cat (:index cat)
	(((cat adj))    ;; either a single adj
	 ((cat ap)      ;; or an ap with no modifiers @@check
	  (describer none)
	  (qualifier none))
	 ((cat list))   ;; no check on lists
	 ((cat verb)
	  (control (not (word-missing path)))
	  (ending past-participle)
	  (modifier-type objective))
	 ((cat verb)
	  (control (not (word-missing path)))
	  (ending present-participle)
	  (modifier-type subjective)))))))))

(def-alt classifier (:demo "Is there a classifier?")
  (((classifier none))
   ((classifier given)
    (classifier ((synt-funct classifier)))
    ({^ pattern} (dots classifier head dots))
    (classifier
     ((alt classifier-cat (:index cat)
	(((cat np-head))
	 ((cat adj))
	 ((cat ap))
	 ((cat trivial-proper))
	 ((cat np))

	 ;; JR+9/1/92
	 ((cat score))

	 ;; an $8 letter
	 ((cat #(under cardinal)))

	 ((cat #(under list)))  ;; no check on lists
	 ((cat #(under verb))
	  (control (not (word-missing path)))
	  (ending present-participle)
	  (modifier-type subjective)))))))))


(def-alt qualifier
  (:demo "Is there a qualifier? Is it a PP or a clause?")
  (((qualifier none))
   ((qualifier given)

    ;; dots added 4/24/93 to allow split quantity constituent,
    ;; e.g., 2 games in a row at home
    ({^ pattern} (dots head dots qualifier focusing-after))
    (:& qualifier-itself))))

;; Also for the qualifier of a conjunction: see modifiers-of-all in complex.lisp
(def-conj qualifier-itself
    (qualifier
     ((synt-funct qualifier)
      (alt qualifier-cat (:index cat)
	(((cat pp)
	  ;; the queen, namely Ruth,  (no after SURGE 2.3)
	  (alt pp-qualifier-restrictive
	    (((restrictive #(under no)))
	     ((restrictive yes))))
	  ;; send features of qualifier just to np of pp.
	  ;; This is messy - should be a different constituent.
	  ;; default prep is "of".
	  (opt ((prep ((lex "of")))))
	  (np ((syntax {^2 syntax})
	       (semantics {^2 semantics})
	       (lex {^2 lex}))))
	 ((cat #(under list)))    ;; an heterogeneous list of qualifiers
	 ;; "The elephant that came to brunch"
	 ;; "The game he played so wonderfully"

	 ;; "The fare specified on the ticket"
	 ;; Debatable whether these are adjectives or
	 ;; passive-participles - tests in general are:
	 ;; If can add very - is an adjective
	 ;; If can change "is" by "seems" or "remains" - is an adj
	 ;; In general, want the ap to have a complement except if
	 ;; there is a reason why not.
	 ((cat #(under ap)))

	 ;; $1.43 a share, five days a week  (after SURGE 2.3)
	 ((cat #(under np)))
	 ;; the room upstairs, six years ago  (after SURGE 2.3)
	 ((cat #(under adv)))

	 ((cat #(under clause))
	  (alt clausal-qualifier (:index mood)
	    (((mood relative))

	     ;; The car repaired by the mechanic
	     ((mood #(under past-participle))
	      (subject none)
	      (binder none))

	     ;; "The time remaining before the buzzer"
	     ((mood #(under present-participle))
	      (subject none)
	      (binder none))

	     ;; "The game to be played tomorrow"
	     ((mood #(under to-infinitive))
	      (binder none))

	     ((mood #(under for-to-infinitive))
	      (binder none))

	     ;; "Their luck when it comes to money"  (after SURGE 2.3)
	     ((mood #(under bound-adverbial))
	      (binder given))

	     ;; "The fact that Ruth opened the letter", "the question who opened it"
	     ((mood #(under bound-nominal))))))))

      (alt qualifier-restrictive (:index restrictive)
	   (((restrictive yes)
	     (punctuation ((before none))))
	    ((restrictive no)
	     (punctuation ((before ",") (after ","))))
	    ;; other marks that are given: ( ... ), -- ... --  (after SURGE 2.3)
	    ((restrictive yes)
	     (punctuation given))
	    ((restrictive no)
	     (punctuation given)))))))


(def-alt np-case (:index (syntax case))
  (:demo "Is this a possessive NP?")
  (((syntax ((case subjective))))
   ((syntax ((case given)))
    (syntax ((case ((alt (objective reflexive)))))))
   ((syntax ((case #(under possessive))))
    (alt (((semantics ((qualifier none)))
	   (head ((feature possessive))))
	  ;; at the end of the phrase: the king of England's car  (after SURGE 2.3)
	  ((semantics ((qualifier given)))
	   (:! qualifier-before-s)
	   (punctuation ((append-after "'s")))))))))


;; The king of England's sister, but not: Ruth, who is tired,'s sister   (the sister of Ruth, who is tired)
(def-alt qualifier-before-s
  (((control (not (and (subsume 'possessive #@{^ syntax case}) (subsume 'no #@{^ semantics qualifier restrictive})))))
   ;; Fail without trying more: see define-bk-class in gr-modular.lisp
   ((control (and (subsume 'possessive #@{^ syntax case}) (subsume 'no #@{^ semantics qualifier restrictive})))
    (modifier-refused yes)
    (modifier-refused none))))



;; ============================================================
(provide "np")
;; ============================================================
