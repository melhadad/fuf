;;; -*- Mode:Lisp; Syntax:Common-Lisp; Package: -*-
;;; -----------------------------------------------------------------------
;;; File:         determiner.lisp
;;; Description:  Grammatical systems for determiners
;;; Author:       Michael Elhadad
;;; Created:      19 Dec 1991
;;; Modified:     14 Jul 92: Allow status to be a string.
;;;               19 Aug 92: Move cardinal/ordinal to gr-modular cats.
;;;                          Use head-determiner to decide use of "the"
;;;                          with proper name (the happy Jacques)
;;;                          Use multiplier/fraction to decide use of "the"
;;;                          with (countable no): (three times the butter).
;;;                5 Jul 95: SURGE 2.2 VERSION
;;;                          Add compound cardinal and ordinal
;;;                          "10 XX in a row" "10th straight XX"
;;;                          Add possessive-relative case (whose car is that?)
;;;               28 Dec 26: SURGE 2.4 VERSION
;;;                          The last two letters, with last as lex of ordinal
;;;                          Twice the price
;;;                          Possessors: date (after SURGE 2.3), measure, partitive
;;;                          A possessive pronoun waits for the index it shares
;;;               29 Dec 26: How many letters, how much butter (after SURGE 2.3)
;;;                          Which of the letters.  Whichever letter
;;;                          Most of my letters, enough of these letters
;;;                          A small number of letters, a large amount of butter
;;;                          Two other letters, but the other two letters
;;;                          Almost every letter, by reference-type each or every
;;;                          The second two letters
;;;                          cardinal-value and ordinal-value (two or 2) are
;;;                          used by the determiner too
;;;                          None of my letters, neither of them (none-of)
;;;                          Some, any or either of them (partial-of)
;;;                          No more letters, but not: no few letters
;;;                          Without a noun: none, all, mine, hers
;;;                          (possessive-without-noun)
;;;                          focusing-adverb before them all
;;;               30 Dec 26: Two more letters, two fewer letters
;;;                          (more-with-number)
;;; -----------------------------------------------------------------------
;;; FUF - a functional unification-based text generation system. (Ver. 5.4)
;;;
;;; Copyright (c) 1987-2027 by Michael Elhadad.
;;;
;;; Released under the MIT License. See the file LICENSE.
;;; -----------------------------------------------------------------------

(in-package "FUG5")


;; ============================================================
;; DETERMINER
;; ============================================================
;; Get head-cat head-case head-denotation from head of np.
;; Allow for number dual
;; Check for syntax before countable/number

;; Features of interest:
;; definite yes/no
;; countable yes/no
;; partitive no/yes
;; interrogative yes/no
;; possessive yes/no
;; number singular/dual/plural
;; reference-number singular/dual/plural (number of reference set)
;; distance far/near
;; selective yes/no
;; total +/-/none
;; orientation +/-
;; degree +/-/none
;; evaluative yes/no
;; evaluation +/-
;; status none/same/different/mentioned/specific/usual/entire
;; From NP:
;; head-case objective/subjective...
;; head-cat pronoun/common/proper
;; head-denotation quantity/season/institution/transportation/meal/illness

;; TODO
;; partitive no/measure/typical/general/quantifier
;; reference-type specific/non-specific
;;   non-specific: quantifier/generic
;;     quantifier: universal/existential/negative/degree/evaluative
;;       features: total/partial/orientation/evaluation
;;     generic: typical/definition (check out when plural/a/the -
;;              depending on denotation natural-kind or derived.
;;              e.g., a tiger is an animal, the tiger eats a lot, white
;;              tigers are ferocious. (derived -> plural).
;;   specific: as is now.

(def-alt det-given
  ;; Is determiner specified in input?
  ;; Check any of the features that can require usage of a det
  ;; Used in particular to decide whether a pronoun should have a det
  (((partitive no)
    (reference-number none)
    (selective none)
    (total none)
    (orientation none)
    (degree none)
    (evaluative none)
    (evaluation none)
    (status none)
    (fraction none)
    (multiplier none)
    (pre-det none)
    (determiner-given no))
   ((determiner-given yes))))


(def-conj det
  (cat det)
  ;; pre-det can be post det for all or both + can have of before det
  (pattern (dots det dots deictic2 ordinal dots))
  (cset ((- deictic2 ordinal cardinal quantifier)))
  (complex none)
  (generic-cat det)                  ;; for conjunctions

  ;; Decide whether to use a quantifier
  ;; If quantitative is yes, can still be expressed in the det part, with
  ;; things like "many"? Aha! No, if we adopt Halliday's view:
  ;; in "many cars" many is not like "the cars" it is like "three cars".
  ;; That is, it is still a quantifier, not a det.
  ;; quantifier-det remains useful for each/every/some/any.
  ;; NOTE: the list of none enforces the implication that if any of the
  ;; feature is given then quantitative is yes.
  (alt quantitative (:index quantitative)
    (((quantitative no)
      (exact none)
      (orientation none)
      (comparative none)
      (superlative none)
      (evaluative none)
      (quantifier none)
      (cardinal none))
     ((quantitative yes)
      ;; Should be reviewed with approx adverbs in cardinal
      ;; About 3 men.
      (alt quant-yes (:index exact)
           (((exact yes)
             (cardinal given)
             (quantifier none))
            ((exact no)
             (cardinal none)
             (quantifier ((cat phrase)))))))))

  ;; Defaults:
  ;; - countable yes / definite yes
  ;; - countable no / definite no
  ;; The order of the branches sets the defaults
  (alt countable-definite-default
       (((countable yes)
         (definite yes))
        ((countable no)
         (definite no))
        ((countable yes)
         (definite no))
        ((countable no)
         (definite yes))))

  ;; Next choice is whether total is expressed through pre-det or within
  ;; det (all is definitely a det in "all cars").  Basically, it looks safe
  ;; to always assume total implies a pre-det. (all as a det would be
  ;; indefinite plural so we can assume that "all cars" is "all @ cars".)
  ;; We'll keep total yes / orientation - expressed as a quantifier-det for
  ;; neither and no.
  ;; How about a "none of" as a pre-det? Funny that no grammar I have
  ;; mentions "none" in the determiner section.
  ;; 29 Dec 26: none of is now a pre-det, with (partitive yes): see none-of.
  (alt pre-det-total (:index total)
    (((total #(under +))
      (alt (((number plural))
            ((countable no))))
      (total-realized pre-det)
      (pre-det ((type total))))
     ;; each letter, but all of it, all of the letter
     ((total #(under +))
      (partitive no)
      (number singular)
      (countable yes)
      (total-realized det))
     ((total #(under -))
      (partitive no)
      ;; no letter, no more letters, but not: no few letters
      (alt (((quantifier none))
	    ((comparative #(under yes)))))
      (total-realized det)
      (pre-det none))
     ;; none of my letters, neither of them
     ((total #(under -))
      (partitive #(under yes))
      (total-realized pre-det)
      (pre-det ((type total))))
     ((total none)
      (total-realized none))))


  ;; Deal with pre-det
  (:! pre-det)

  ;; Deictic2 Halliday IFG p.162
  (:! deictic2)

  ;; Ordinal system
  (:! ordinal)

  ;; Cardinal exclusive with quantifier
  (alt cardinal-quantifier
      (((cardinal none))
       ((cardinal given)
        (quantifier none)
	;; which of the two letters, both of the two letters; but two of the letters is (cat partitive)
	(alt cardinal-partitive (:index partitive)
	  (((partitive no))
	   ((partitive #(under yes))
	    (pre-det given))))
	(:! more-with-number)
        (alt cardinal-position
	  (;; two other letters
	   ((control (number-first path))
	    (pattern (dots det dots cardinal dots deictic2 ordinal dots)))
	   ;; the other two letters
	   ((control (not (number-first path)))
	    (pattern (dots det dots cardinal more-or-fewer)))))
        (cardinal ((cat ((alt (cardinal compound-cardinal))))))
	;; Two or 2?  The number itself can be unified too late for this:
	;; In which two of my gardens does Dan think Peter slept?
	(alt cardinal-in-words
	  (((control (numberp #@{^ cardinal value}))
	    (cardinal ((:! cardinal-value))))
	   ((control (not (numberp #@{^ cardinal value})))))))))

  ;; Quantifier system
  (:! quantifier)

  ;; The determiner itself
  (:! det-type))



;; Two more letters, one more letter, at least two fewer letters
;; What says how many letters without a number contradicts one: not two too many letters, two most letters.
(def-alt more-with-number (:index comparative)
  (((comparative no)
    (superlative no)
    (evaluative no)
    (evaluation none)
    (orientation none)
    (more-or-fewer none))
   ((comparative #(under yes))
    (superlative no)
    (evaluative no)
    (evaluation none)
    (countable yes)
    (definite no)
    (partitive no)
    (total none)
    (selective none)
    (distance none)
    (interrogative no)
    (possessive no)
    (status none)
    (ordinal none)
    (pre-det none)
    (more-or-fewer ((cat phrase)))
    (alt two-more (:index orientation)
      (((orientation +)
	(more-or-fewer ((lex "more"))))
       ((orientation #(under -))
	(more-or-fewer ((lex "fewer")))))))))


;; The cat fraction has features num, det and digit
(def-alt pre-det
  (((pre-det none))
   ((pre-det given)
    (alt pre-det1 (:index (pre-det type))
      (((pre-det ((type total)))
	(cset ((- pre-det of)))
	;; Cooccurrence constraints with det (Quirk p.140 4.19)
	;; Ignore half.
	(pre-det ((cat article)))
	(alt pre-det-total-word (:index total)
	  (((total #(under +))
	    ;; all the many letters, all my few letters, but not: all a few letters, all enough butter
	    (alt total-and-quantifier
	      (((quantifier none))
	       ((definite yes)
		(evaluative no)
		(countable yes))
	       ((definite yes)
		(evaluative no)
		(countable #(under no))
		(orientation #(under -)))))
	    (alt (((number #(under dual))
		   (countable yes)
		   (quantifier none)
		   (pre-det ((lex "both"))))
		  ((number plural)
		   (countable yes)
		   (pre-det ((lex "all"))))
		  ((number singular)
		   (countable yes)
		   (pre-det ((lex "all")))
		   (definite yes))
		  ((countable no)
		   (pre-det ((lex "all")))))))
	   ((total #(under -))
	    (quantifier none)
	    (alt none-of (:index reference-number)
	      (((reference-number #(under dual))
		(countable yes)
		(number plural)
		(pre-det ((lex "neither"))))
	       ((control (not (subsume 'dual #@{^ reference-number})))
		(pre-det ((lex "none")))))))))
	;; Put after head? Use of? Necessary for pronouns
	;; "them all" "all of them"
	;; For others, preferred when quantifier/cardinal is used.
	(alt pre-det-total-position
	  (((head-cat pronoun)
	    (ordinal none)
	    (cardinal none)
	    (alt pre-det-post-head (:index partitive)
              (
               ;; them all
               ((pattern (det dots))
		(partitive no)
		({^ pattern} (focusing-adverb adverb determiner head {^ determiner pre-det} dots)))
               ;; all of them
	       ((of ((cat prep) (lex "of")))
		(partitive yes)
		(definite yes)
		(cset ((- of)))
		(pattern (pre-det of det dots))
		(deictic2 none)))))
	   ((head-cat ((alt (common proper))))
	    (alt (((alt total-of-non-pro
                        (((quantifier given))
			 ((cardinal given))))
                   (alt total-of-non-pro-partitive
                        (((partitive no)
                          ;; both the last 2 days
                          (pattern (pre-det det dots)))
                         ((partitive yes)
                          (definite yes)
                          ;; both of the last 2 days
                          (of ((cat prep) (lex "of")))
                          (cset ((- of)))
                          (pattern (pre-det of det dots))))))
		  ((quantifier none)
		   (cardinal none)
                   (alt total-of-non-pro-partitive2
                        (((partitive no)
                          ;; all the ships
                          (pattern (pre-det det dots)))
                         ((partitive yes)
                          (definite yes)
                          ;; all of the ships
                          (of ((cat prep) (lex "of")))
                          (cset ((- of)))
                          (pattern (pre-det of det dots))))))))))))

       ;; some of the letters, any of them, either of my letters
       ((pre-det ((type partial) (cat article)))
	(alt partial-of (:index reference-number)
	  (((reference-number #(under dual))
	    (countable yes)
	    (number plural)
	    (pre-det ((lex "either"))))
	   ((control (not (subsume 'dual #@{^ reference-number})))
	    (alt (:index reference-polarity)
	      (((reference-polarity #(under -))
		(pre-det ((lex "any"))))
	       ((reference-polarity +)
		(pre-det ((lex "some")))))))))
	(partitive yes)
	(definite yes)
	(quantifier none)
	(of ((cat prep) (lex "of")))
	(cset ((- pre-det of)))
	(pattern (pre-det of det dots)))

       ;; which of the letters, which of them
       ((pre-det ((type question) (cat article) (lex "which")))
	(alt which-of-ever (:index wh-ever)
	  (((wh-ever none))
	   ((wh-ever #(under yes))
	    (pre-det ((punctuation ((append-after "ever"))))))))
	(partitive yes)
	(definite yes)
	(countable yes)
	(number plural)
	(of ((cat prep) (lex "of")))
	(cset ((- pre-det of)))
	(pattern (pre-det of det dots)))

       ;; type multiplier: Quirk p.142 4.20
       ((pre-det ((type multiplier)))
	(pattern (pre-det dots det dots))
	;; Cooccurrence constraints
	;; *****  Check them: find example of mult + count.plur
	(alt (((countable yes)
	       (number plural))
	      ((countable no))
	      ((countable yes)
	       (number singular)
	       (head-denotation quantity))))
	(definite yes)
	;; Value x times
	(alt (((pre-det ((value 1)
			 (cat phrase)
			 (lex "once"))))
	      ((pre-det ((value 2)
			 (cat phrase)
			 (lex ((ralt ("double" "twice")))))))
	      ((pre-det ((control (numberp #@{^ value}))))
	       (times ((cat phrase) (lex "times")))
	       (pre-det ((cat cardinal)))
	       (cset ((- times)))
	       (pattern (pre-det times det dots))))))

       ;; type fraction: Quirk p.142 4.21
       ((pre-det ((type fraction)
		  (cat fraction)))
	(alt pre-det-fraction
	  (((partitive yes)
	    ;; "half of the boxes", "half of an hour"
	    (of ((cat prep) (lex "of")))
	    (cset ((- of)))
	    (pattern (pre-det of det dots)))
	   ((partitive no)
	    ;; "half an hour", "half the people"
	    ;; Should restrict it to HALF only *****
	    (pattern (pre-det det dots)))))))))))



(def-conj fraction
  (cat fraction)
  (control (numberp #@{^ num}))
  (control (numberp #@{^ den}))
  (digit ((alt (no yes)))))


(def-alt deictic2
  (((status none)
    (deictic2 none))
   ((control (stringp #@{^ status}))
    (deictic2 ((cat adj) (lex {^2 status}))))
   ((status given)
    (deictic2 ((cat adj)
	       (type {^ ^ status})
	       (alt (((lex given))
		     ((type same)
		      (lex ((ralt ("same" "identical")))))
		     ((type different)
		      (lex ((ralt ("other" "different")))))
		     ((type mentioned)
		      (lex ((ralt ("given" "above" "aforementioned")))))
		     ((type specific)
		      (lex ((ralt ("particular" "certain" "specific"
				   "original" "special")))))
		     ((type usual)
		      (lex ((ralt ("usual" "well-known" "normal"
				   "typical" "habitual" "expected")))))
		     ((type entire)
		      (lex ((ralt ("entire" "complete" "whole"))))))))))))

;; Stylistic rule: numbers less than 10 in letters, others in digits.
;; Numbers with a sign are in digits: $5, 5% (but five percent with (digit no)).
(def-alt cardinal-value
  (((prefix given)
    (digit yes))
   ((percent given)
    (digit yes))
   ((value given)
    (control (and (integerp #@{^ value})
		  (> #@{^ value} 0)
		  (< #@{^ value} 11)))
    (digit no))
   ((digit yes))
   ((digit #(under no)))
   ((digit #(under roman)))))

(def-alt ordinal-value
  (((value given)
    (control (and (integerp #@{^ value})
		  (> #@{^ value} 0)
		  (< #@{^ value} 11)))
    (digit no))
   ((value +)
    (lex ((ralt ("next" "following" "subsequent")))))
   ((value -)
    (lex ((ralt ("preceding")))))
   ((value <>)
    (lex "other"))
   ((value last)
    (lex "last"))
   ((digit yes))
   ((digit #(under no)))
   ((digit #(under roman)))))


(def-alt ordinal
  (((ordinal none))
   ((ordinal given)
    ;; the first of them is (cat partitive)
    (control (not (eq #@{^ head-cat} 'pronoun)))
    (ordinal ((cat ((alt (ordinal compound-ordinal))))))
    (alt ordinal-in-words
      (((control (numberp #@{^ ordinal value}))
	(ordinal ((:! ordinal-value))))
       ((control (not (numberp #@{^ ordinal value}))))))
    ;; Cf Winograd p.514
    ;; (definite yes) - another, a first option, a last option
    ;; Cf Quirk p.143 4.22
    (alt (((ordinal ((alt (((lex given))	;; a word: the last two letters
			   ((value ((alt (1 + last <>)))))))))
	   (number plural)
	   (countable yes))
	  ((cardinal none)
	   (quantifier none)
	   (number singular)
	   (countable yes))
	  ;; the second two letters
	  ((cardinal given)
	   (number plural)
	   (countable yes)))))))


(def-alt quantifier
  ;; Quirk p.144 4.25 & 4.26
  (((quantifier none))
   ((quantifier any)
    (cardinal none)
    %TRACE-OFF%
    (quantifier ((cat phrase)
		 (countable {^ ^ countable})
		 (orientation {^ ^ orientation})
		 (degree {^ ^ degree})
		 (partitive {^ ^ partitive})
		 (comparative {^ ^ comparative})
		 (superlative {^ ^ superlative})
		 (evaluative {^ ^ evaluative})
		 (evaluation {^ ^ evaluation})))
    %TRACE-ON%
    (alt quantifier-question (:index (quantifier interrogative))
      (((quantifier ((interrogative none)))
	(:! quantifier1))
       ((quantifier ((interrogative #(under yes))))
	(:& how-many))))
    (alt quantifier-position
         (
          ;; some of the last butter
          ((partitive #(under yes))
           (pattern (dots quantifier dots det dots)))
	  ;; how many other letters, a few other letters
	  ((control (number-first path))
	   (pattern (dots det dots quantifier dots deictic2 ordinal dots)))
          ;; the first many parts
          ((control (not (number-first path)))
	   (pattern (dots det dots quantifier))))))))


;; Make it a ralt to allow going to the 3rd branch
(def-alt quantifier1 (:index countable) (:order :random)
  (((countable yes)
    (number plural)
    (quantifier ((:! quant-count-plural))))

   ((countable #(under no))
    (quantifier ((:! quant-mass))))

   ;; This is both for count-plur and mass
   ;; a lot of, lots of, plenty of
   ((definite no)
    (alt (((number plural))
	  ((countable #(under no)))))
    (pre-det none)
    (ordinal none)
    (evaluative no)
    (evaluation none)
    (comparative no)
    (superlative no)
    (partitive yes)
    (degree #(under +))
    (orientation +)
    (full-quantifier yes)
    (quantifier
     ((system open)
      (orientation +)
      (pattern (quant-head of))
      (cset ((- quant-head of)))
      (quant-head ((cat phrase)
		   (lex ((ralt ("a lot" "lots" "plenty"))))))
      (of ((cat prep) (lex "of"))))))))


;; How many letters, how much butter, how few of the letters, how many more letters   (how many after SURGE 2.3)
(def-conj how-many
  (quantifier ((how ((cat phrase) (lex "how")))
	       (cset ((- how quant-head of)))
	       (quant-head ((cat phrase)))
	       (superlative no)
	       (evaluative no)
	       (alt how-much (:index countable)
		 (((countable yes)
		   ({^ number} plural)
		   (alt how-many-more (:index comparative)
		     (((comparative no)
		       (alt (:index orientation)
			   (((orientation +) (quant-head ((lex "many"))))
			    ((orientation #(under -)) (quant-head ((lex "few")))))))
		      ((comparative #(under yes))
		       (alt (:index orientation)
			   (((orientation +) (quant-head ((lex "many more"))))
			    ((orientation #(under -)) (quant-head ((lex "many fewer"))))))))))
		  ((countable #(under no))
		   (alt how-much-more (:index comparative)
		     (((comparative no)
		       (alt (:index orientation)
			   (((orientation +) (quant-head ((lex "much"))))
			    ((orientation #(under -)) (quant-head ((lex "little")))))))
		      ((comparative #(under yes))
		       (alt (:index orientation)
			   (((orientation +) (quant-head ((lex "much more"))))
			    ((orientation #(under -)) (quant-head ((lex "much less"))))))))))))
	       (alt how-many-of (:index partitive)
		 (((partitive no)
		   ({^ definite} no)
		   ({^ full-quantifier} indef)
		   (pattern (how quant-head)))
		  ((partitive #(under yes))
		   ({^ definite} yes)
		   ({^ pre-det} none)
		   (of ((cat prep) (lex "of")))
		   (pattern (how quant-head of)))))))
  ;; however many letters
  (alt how-many-ever (:index wh-ever)
    (((wh-ever none))
     ((wh-ever #(under yes))
      (quantifier ((how ((punctuation ((append-after "ever")))))))))))


(def-alt quant-count-plural (:index orientation)
  ;; Under quantifier
  (((orientation +)
    ;; many, several, a great many, a good many, a few, more, most, enough,
    ;; too many, a large/great/good number of
    (alt quant-count-plural-pos (:index system)
      (((system closed)
	;; The many students
	(alt quant-cppos-eval (:index evaluative)
	  (((evaluative no)
	    (evaluation none)
	    (alt quant-cppos-comp (:index comparative)
	      (((comparative no)
		(superlative no)
		(alt ((({^ definite} yes)
		       (degree #(under +))
		       (lex ((ralt ("many" "several")))))
		      ;; a few of the letters, some of the letters
		      (({^ definite} yes)
		       (partitive yes)
		       ({^ full-quantifier} indef)
		       (alt quant-cppos-part (:index degree)
			 (((degree none)
			   (lex "some"))
			  ((degree #(under -))
			   (lex "a few")))))
		      (({^ definite} no)
		       ({^ full-quantifier} yes)
		       (alt quant-cppos-degree (:index degree)
			 (((degree #(under +))
			   (lex ((ralt ("a great many" "a good many")))))
			  ((degree #(under -))
			   (lex "a few"))
			  ;; some letters, like some butter
			  ((degree none)
			   (lex "some")))))
		      (({^ definite} no)
		       ({^ full-quantifier} indef)
		       (degree #(under +))
		       (lex ((ralt ("many" "several"))))))))
	       ((comparative #(under yes))
		(superlative no)
		({^ pre-det} none)
		(:! quantifier-distance)
		({^ full-quantifier} indef)
		(lex "more"))
	       ((superlative #(under yes))
		(comparative no)
		(degree +)
		({^ pre-det} none)
		(:! quantifier-distance)
		({^ full-quantifier} indef)
		(lex "most")))))
	   ((evaluative #(under yes))
	    (alt quant-cppos-eval-dir (:index evaluation)
	      (((evaluation +)
		(:! enough))
	       ((evaluation -)
		(degree +)
		({^ full-quantifier} indef)
		(lex "too many")))))))
	(:! quant-partitive))
       ((system open)
	;; a great number of students
	(partitive yes)
	(interrogative no)
	(evaluative no)
	(evaluation none)
	(superlative no)
	(comparative no)
	(degree #(under +))
	({^ definite} no)
	({^ full-quantifier} yes)
	(pattern (quant-mod quant-head of))
	(cset ((- quant-mod quant-head of)))
	(quant-head ((cat noun) (lex ((alt (given "number"))))))
	(quant-mod ((cat adj)
		    (lex ((alt (given
				((ralt ("a large" "a great" "a good")))))))))
	({^ head-case} objective)
	(of ((cat prep) (lex "of")))))))
   ((orientation #(under -))
    ;; few, fewer, fewest, enough, too few, a small/tiny number of
    (alt quant-count-plural-neg (:index system)
      (((system closed)
	(alt quant-cpneg-eval (:index evaluative)
	  (((evaluative no)
	    (evaluation none)
	    (alt quant-cpneg-comp (:index comparative)
	      (((comparative no)
		(superlative no)
		({^ full-quantifier} indef)
		(lex "few"))
	       ((comparative #(under yes))
		(superlative no)
		({^ pre-det} none)
		(:! quantifier-distance)
		({^ full-quantifier} indef)
		(lex "fewer"))
	       ((superlative #(under yes))
		(comparative no)
		({^ pre-det} none)
		({^ definite} yes)
		(:! quantifier-distance)
		(lex "fewest")))))
	   ((evaluative #(under yes))
	    (alt quant-cpneg-eval-dir (:index evaluation)
	      (((evaluation +)
		(:! enough))
	       ((evaluation -)
		({^ full-quantifier} indef)
		(lex "too few")))))))
	(:! quant-partitive))
       ((system open)
	(evaluative no)
	(evaluation none)
	(superlative no)
	(comparative no)
        ({^ partitive} yes)
	({^ definite} no)
	({^ full-quantifier} yes)
	(pattern (quant-mod quant-head of))
	(cset ((- quant-mod quant-head of)))
	(quant-head ((cat noun) (lex "number")))
	(quant-mod ((cat adj)))
	(alt (((degree none)
	       (quant-mod ((lex "a small"))))
	      ((degree #(under +))
	       (quant-mod ((lex "a tiny"))))
	      ((quant-mod ((lex given))))))
	(of ((cat prep) (lex "of")))))))))



(def-alt enough (:index partitive)
  ;; Under quantifier: enough letters, enough of the letters
  (((partitive no)
    ({^ definite} no)
    ({^ full-quantifier} yes)
    (lex "enough"))
   ;; enough of my letters, enough of these letters
   ((control (notevery #'(lambda (value) (member value '(nil none no)))
		       (list #@{^ partitive} #@{^2 possessor} #@{^2 distance})))
    (partitive yes)
    ({^ full-quantifier} indef)
    (lex "enough"))))


(def-alt quantifier-distance (:index partitive)
  ;; Under quantifier: more of these letters, not: these more letters
  (((partitive yes))
   ((partitive no)
    ({^ distance} none))))


(def-alt quant-partitive (:index partitive)
  ;; Under quantifier - for closed system, of required for pronouns
  ;; many of them // * many of cars // much of him // * much of butter
  ;; much of the butter // some of the butter
  (((partitive yes)
    ({^ interrogative} no)
    ({^ pre-det} none)
    ({^ definite} yes)
    (pattern (quant-head of))
    (quant-head ((lex {^ ^ lex}) (cat article)))
    (of ((cat prep) (lex "of")))
    (cset ((- quant-head of))))
   ((partitive no)
    ({^ head-cat} ((alt (common proper)))))))


(def-alt quant-mass (:index system)
  ;; Under quantifier
  (((system closed)
    (alt quant-mass-closed-eval (:index evaluative)
      (((evaluative no)
	(evaluation none)
	;; a little, some, much, more, most / little, less, least
	(alt quant-mass-closed-comp (:index comparative)
	  (((comparative no)
	    (superlative no)
	    ({^ ordinal} none)
	    (alt quant-mass-closed1 (:index orientation)
	      (((orientation +)
		({^ full-quantifier} yes)
		(alt quant-mass+ (:index degree)
		  (((degree none)
		    (lex "some"))
		   ((degree #(under +))
		    (lex "much"))
		   ((degree #(under -))
		    (lex "a little")))))
	       ((orientation #(under -))
		({^ full-quantifier} indef)
		(lex "little")))))
	   ((comparative #(under yes))
	    (superlative no)
	    ({^ pre-det} none)
	    ({^ ordinal} none)
	    (alt quant-mass-closed2 (:index orientation)
	      (((orientation +)
		({^ full-quantifier} indef)
		(lex "more"))
	       ((orientation #(under -))
		({^ full-quantifier} indef)
		(lex "less")))))
	   ((superlative #(under yes))
	    (comparative no)
	    ({^ pre-det} none)
	    ({^ ordinal} none)
	    ({^ full-quantifier} indef)
	    (degree +)
	    (alt quant-mass-closed3 (:index orientation)
	      (((orientation +)
		(lex "most"))
	       ((orientation #(under -))
		(lex "least"))))))))
       ((evaluative #(under yes))
	(alt quant-mass-eval-dir (:index evaluation)
	  (((evaluation +)
	    ({^ full-quantifier} yes)
	    (lex "enough"))
	   ((evaluation -)
	    (alt quant-mass-eval-neg (:index orientation)
	      (((orientation +)
		({^ full-quantifier} indef)
		(lex "too much"))
	       ((orientation -)
		({^ full-quantifier} indef)
		(lex "too little"))))))))))
    (:! quant-partitive))
   ((system open)
    ;; a good deal of, a small/large quantity of
    (evaluative no)
    (evaluation none)
    (superlative no)
    (comparative no)
    ({^ partitive} yes)
    ({^ definite} no)
    ({^ full-quantifier} yes)
    (of ((cat prep) (lex "of")))
    (pattern (quant-mod quant-head of))
    (cset ((- quant-mod quant-head of)))
    (alt quant-mass-open (:index orientation)
      (((orientation +)
	(degree #(under +))
	(quant-head ((cat noun) (lex "deal")))
	(quant-mod ((cat adj) (lex ((alt (given
					  ((ralt ("a great" "a good"))))))))))
       ((quant-head ((cat noun) (lex ((ralt ("quantity" "amount"))))))
	(alt quant-mass-open-partitive (:index orientation)
	  (((orientation +)
	    (degree #(under +))
	    (quant-mod ((cat adj) (lex ((alt (given
					      ((ralt ("a large" "a great"
						      "a good"))))))))))
	   ((orientation #(under -))
	    (quant-mod ((cat adj) (lex "a small"))))))))))))



(def-alt det-type (:index cat)
  (:demo "Is this a demonstrative, possessive or article determiner?")
  (((cat article-det)
    (alt (((total none))
	  ((total-realized #(under pre-det)))))
    (selective none)
    (distance none)
    (interrogative no)
    (possessive no)
    (det ((cat article)))
    (:! article-det))

   ;; if quantification is realized by full quantifier
   ;; - then det is article-det
   ;; some of the butter / several of the cars
   ;; but * several of cars
   ;; @TODO: Seems to be a recursive issue in partitives - not flat.
   ;; several of the many first issues
   ;; But most of these letters, some of my butter, a few of Ruth's letters
   ((full-quantifier given)
    (interrogative no)
    (distance none)
    (possessive no)
    ;; all the many letters, but not: no few letters
    (alt (((total none))
	  ((total-realized #(under pre-det)))))
    (det ((cat article)))
    (:! article-det))

   ((cat possessive-det)
    (possessive #(under yes))
    (definite yes)
    (selective none)
    (interrogative no)
    (distance none)
    (reference-type specific)
    ;; all my letters, but not: every my letter, no my letter
    (alt (((total none))
	  ((total-realized #(under pre-det)))))
    (possessor {^ det})
    (:! possessive-det))

   ((cat question-det)
    (interrogative #(under yes))
    (total none)
    (distance none)
    ;; can be possessive question: "whose bag"
    ;; reference-type ?
    ;; selective / definite determined by question
    (:& question-det))

   ((cat demonstrative-det)
    (definite yes)
    ;; all this work, but not: every this letter, no this letter
    (alt (((total none))
	  ((total-realized #(under pre-det)))))
    (selective none)
    (interrogative no)
    (possessive no)
    (distance given)
    (reference-type specific)
    (det ((cat article)))
    (:! demonstrative-det))

   ((cat quantifier-det)
    (interrogative no)
    (distance none)
    (possessive no)
    (reference-type non-specific)
    (det ((cat article)))
    (:! quantifier-det))))


(def-alt demonstrative-det (:index distance)
  (:demo "Is this a reference to a near or to a far object?")
  (((distance near)
    (alt (:index number)
	(((number singular)
	  (det ((lex "this"))))
	 ((number #(under plural))
	  (det ((lex "these")))))))
   ((distance #(under far))
    (alt (:index number)
	(((number singular)
	  (det ((lex "that"))))
	 ((number #(under plural))
	  (det ((lex "those")))))))))


(def-alt possessive-det
  ;; Careful here on the meaning of number:
  ;; distinguish between number of the possessive det and of the
  ;; head of the np.  In [my first two years] my is singular and
  ;; years is plural...
  ;; Features of the possessor det are under possessor (which is
  ;; conflated with head).
  (((possessor ((cat #(under relative-pronoun))))
    (cset ((- possessor det)))
    (possessor ((lex "whose"))))

   ((possessor ((cat #(under question-pronoun))))
    (cset ((- possessor det)))
    (possessor ((lex "whose")
		(alt whose-ever (:index wh-ever)
		  (((wh-ever none))
		   ;; whosever letter
		   ((wh-ever #(under yes))
		    (punctuation ((append-after "ever")))))))))

   ;; Without a noun: Ruth opened mine.  A letter of hers.
   ((control (stands-alone path))
    (cset ((- possessor det)))
    (possessor ((cat #(under pronoun))
		(:! possessive-without-noun))))

   ((cset ((- possessor det)))  ;; must also say det even though det/poss
				;; are conflated (bug with cset).
    (control (not (stands-alone path)))
    (possessor
     ((cat #(under pronoun))
      (alt (:index person) (:wait person)
	  (((person #(under first))
	    (alt (:index number) (:wait number)
		(((number singular)
		  (lex "my"))
		 ((number plural)
		  (lex "our")))))
	   ((person #(under second))
	    (lex "your"))
	   ((person third)
	    (alt poss-pron-num (:index number) (:wait number)
		(((number singular)
		  (alt (:index gender) (:wait gender)
		      (((gender #(under masculine))
			(lex "his"))
		       ((gender #(under feminine))
			(lex "her"))
		       ((gender neuter)
			(lex "its")))))
		 ((number #(under plural))
		  (lex "their"))))))))))
   ;; Monday's letter, three days' work, two of the nurses' car: these phrases have no case
   ;; (date after SURGE 2.3)
   ((possessor ((cat ((alt (#(under date) #(under measure) #(under partitive)))))
		(punctuation ((append-after "'s"))))))
   ;; Regular NP will get an 's
   ((possessor ((cat ((alt (common proper))))
		(syntax ((case possessive))))))))


(def-alt possessive-without-noun (:index person) (:wait person)
  ;; Under possessor
  (((person #(under first))
    (alt (:index number) (:wait number)
	(((number singular)
	  (lex "mine"))
	 ((number plural)
	  (lex "ours")))))
   ((person #(under second))
    (lex "yours"))
   ((person third)
    (alt (:index number) (:wait number)
	(((number singular)
	  (alt (:index gender) (:wait gender)
	      (((gender #(under masculine))
		(lex "his"))
	       ((gender #(under feminine))
		(lex "hers"))
	       ((gender neuter)
		(lex "its")))))
	 ((number #(under plural))
	  (lex "theirs")))))))


(def-alt article-det (:demo "Choose between A, THE and nothing")
  (((definite yes)
    ;; Deal with zero-article nouns
    (alt article-det-definite
	 (((head-denotation #(under zero-article-thing))
	   (det ((lex ""))))
	  ;; Without a noun: all, all of the letters, both of us
	  ((control (and (eq #@{^ pre-det type} 'total) (stands-alone path)))
	   (det ((lex ""))))
          ((head-denotation #(under article-thing))
	   (det ((lex "the"))))
          ;; twice the price
          ((head-denotation #(under quantity))
	   (det ((lex "the"))))
	  ((head-cat proper)
	   (alt number-proper (:index number)
	     (((number singular)
	       ;; JR-added alt
	       (alt article-det-describer
		   (((alt head-describer (((head-describer #(under yes))
					   (det ((lex "the"))))
					  ((det ((lex ""))))))))))
	      ((number plural)
	       (full-quantifier ((alt (none #(under indef)))))
	       (det ((lex "the")))))))
	  ;; both of them, many of them
	  ((head-cat pronoun)
	   (det ((lex ""))))
	  ((countable #(under no))
	   ;; JR-added alt: three times *the* butter
	   (ALT (((pre-det ((type #(under multiplier))))
		  (det ((lex "the"))))
		 ((pre-det ((type #(under fraction))))
		  (det ((lex "the"))))
                 ;; definite uncountable - the?
		 ((det ((lex "the")))))))
	  ((head-cat common)
	   (countable yes)
	   (head-denotation article-thing)
	   (full-quantifier ((alt (none #(under indef)))))
	   (det ((lex "the"))))
	  ((full-quantifier #(under yes))
	   (det ((lex "")))))))

   ((definite #(under no))
    (countable yes)
    (alt article-det-indefinite
	 (((full-quantifier ((alt (#(under yes) #(under indef)))))
	   (det ((lex ""))))
	  ((number singular)
	   (full-quantifier none)
	   (cardinal none)
	   (det ((lex "a"))))
	  ((partitive #(under yes))
	   (full-quantifier none)
	   (cardinal none)
	   (det ((lex "a"))))
	  ((cardinal given)
	   (det ((lex ""))))
	  ((number #(under plural))
	   (partitive no)
	   (det ((lex "")))))))

   ((countable #(under no))
    (definite no)
    (alt partitive-mass (:index partitive)
      (((partitive #(under yes))
	(full-quantifier none)
	(alt (((head-cat ((alt (common proper)))))
	      ((head-cat pronoun)
	       (quantifier given))))
	(det ((lex "a"))))
       ((full-quantifier ((alt (#(under yes) #(under indef)))))
	(det ((lex ""))))
       ((partitive no)
	(det ((lex "")))))))))


(def-conj question-det
  (:! question-det-word)
  (alt question-det-ever (:index wh-ever)
    (((wh-ever none))
     ;; whichever letter, whosever letter
     ((wh-ever #(under yes))
      (possessor ((alt (none ((cat #(under pronoun)))))))
      (det ((punctuation ((append-after "ever"))))))
     ;; whichever nurse's letter
     ((wh-ever #(under yes))
      (possessor ((cat ((alt (common proper))))
		  (determiner ((det ((punctuation ((append-after "ever")))))))))))))

(def-alt question-det-word (:index possessive)
  (((possessive no)
    (selective yes)
    (det ((cat article) (lex "which"))))
   ((possessive no)
    (selective no)
    (det ((cat article) (lex "what"))))
   ;; Whose car is that?
   ((possessive yes)
    (definite yes)
    (alt (((possessor none))
	  ((possessor ((cat #(under pronoun)))))))
    (cset ((- possessor)))
    (det ((cat article) (lex "whose"))))
   ;; Which man's car is that?
   ((possessive yes)
    (definite yes)
    (possessor given)
    (det {^ possessor})
    (possessor ((cat ((alt (common proper))))   ;; not pronoun
		(syntax ((case possessive)))
		(cset ((- determiner)))
		(determiner ((det ((lex "which")
				   (cat article)))
			     (pattern (det dots))
			     (possessive no)
			     (interrogative yes)
			     (selective yes))))))))


;; If total is already expressed in pre-det, det is ""
(def-alt quantifier-det (:index total)
  (((total #(under +))
    (total-realized det)
    (countable yes)
    ;; all, each, both, every
    (alt quant-total-number+ (:index number)
      (((number singular)
	(reference-number #(under dual))
        (det ((lex "each"))))
       ((number singular)
        (reference-number plural)
        ;; Every vs. Each:
        ;; http://www.bbc.co.uk/worldservice/learningenglish/grammar/learnit/learnitv110.shtml
        ;; Adv/Every: "Almost, nearly, practically every person in the room."
        ;; Reference-number dual/Each: "On each leg" / "*On every leg"
        ;; Each distributive / Every collective
        (alt each-every
	  (((control (not (or (consp #@{^2 adverb}) (eq #@{^ reference-type} 'collective))))
	    (det ((lex ((alt ("each" "every")))))))
	   ((control (or (consp #@{^2 adverb}) (eq #@{^ reference-type} 'collective)))
	    (det ((lex "every")))))))
       ((number #(under dual))
	(quantifier none)
	(det ((lex "both"))))
       ((number plural)
	(det ((lex "all")))))))
   ((total #(under -))
    (total-realized det)
    (alt quant-total-number- (:index number)
      (((reference-number #(under dual))
	(number singular)
	(det ((lex "neither"))))
       ;; No letter, but without a noun: none, none of my letters
       ((control (not (stands-alone path)))
	(det ((lex "no"))))
       ((control (stands-alone path))
	(det ((lex "none")))))))
   ((total given)
    (total-realized pre-det)
    (det ((lex ""))))
   ((total none)
    ;; one, either, some, any
    (alt quant-partial (:index selective)
      (((selective yes)
	;; one, either, some, any
	(alt quant-partial-sel (:index reference-number)
	  (((number singular)
	    (reference-number #(under dual))
	    (countable yes)
	    (det ((lex "either"))))
	   ((number singular)
            (reference-number singular)
            (countable yes)
	    (det ((lex "one"))))
	   (;; number/countable unmarked
	    (reference-number plural)
	    ;; OH NO!!! THE ANY/SOME ALTERNATION!!!! *****
	    ;; Check summary of problems in Winograd's notes on semantics
	    ;; and in Robin Lakoff's paper.  Basically use some in positive
	    ;; clauses, any in any "negative" context.  Check out influence
	    ;; of Argumentation on this definition of negative.
            (alt any-some
                 (((reference-polarity +)
                   (det ((lex "some"))))
                  ((reference-polarity #(under -))
                   (det ((lex "any"))))))))))
       ((selective no)
	(alt quant-partial-non-sel (:index countable)
	  (((countable yes)
	    (number plural)
	    (evaluative #(under yes))
	    (det ((lex "enough"))))
	   ((countable yes)
	    (number singular)
	    (full-quantifier none)
	    (head-cat ((alt (common proper))))
	    (partitive no)
	    (det ((lex "a"))))
	   ((countable #(under no))
	    (evaluative #(under yes))
	    (det ((lex "enough"))))
	   ((countable #(under no))
	    (degree +)
	    (evaluative no)
	    (det ((lex "much"))))
	   ((countable #(under no))
	    (det ((lex "some"))))))))))))


;; ============================================================
(provide "determiner")
;; ============================================================
