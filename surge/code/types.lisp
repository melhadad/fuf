;;; -*- Mode:Lisp; Syntax:Common-Lisp; Package: -*-
;;; -----------------------------------------------------------------------
;;; File:         types.lisp
;;; Description:  All type definitions used in the grammar,
;;;               and the functions used in its control expressions
;;; Author:       Michael Elhadad
;;; Created:      19 Dec 1991
;;; Modified:     23 Dec 1991: added "grouping" types to make hierarchy
;;;                            look nicer in the map.
;;;               26 Dec 1991: added question-det and quantifier-det
;;;               28 Dec 1991: changed pronp to pronoun.
;;;               12 May 1992: added collective-set distributive-set
;;;               19 Aug 1992: added person-name, basic-proper, compound-proper
;;;                8 Jul 1993: added addresses & dates (later under np for irs)
;;;                5 Jul 1995: SURGE 2.2 VERSION
;;;                            Removed trivial-name
;;;                            Added adv-p
;;;                            Specialized wh into
;;;                            wh-partial, wh-full, wh-possessive
;;;                            Removed nominalized-ing and verbal-clause
;;;                            Added complex for cardinal and ordinal
;;;                            Added possessive-relative
;;;               19 May 1996: Package all defs in one function
;;;                            (reset-surge-types)
;;;               28 Dec 2026: SURGE 2.4 VERSION
;;;                            Added object-case, possessive-determiner,
;;;                            wh-nominal, wh-ever-nominal, absolute-time and
;;;                            utterance; complex adv
;;;                            Added functions for (control ...): same-place,
;;;                            by-obj-scoped, agent-in-front, coreferent, anaphoric,
;;;                            shared-index, agrees, non-finite-verb,
;;;                            starts-with-displaced, deciding-conjunct,
;;;                            joint-person, person-inside, stands-for-preposition,
;;;                            and for ellipsis
;;;               29 Dec 2026: Added functions for the places of adverbials, and for
;;;                            questions with a noun: question-word, asks,
;;;                            asks-itself, prepositional, counts-several,
;;;                            one-or-mass, number-first, definite-after-of,
;;;                            has-noun, needs-determiner, asking-part,
;;;                            preposition-to-add, one-name, part-of-one,
;;;                            partial-of, stands-alone, needs-words; and for
;;;                            relative clauses: relative-part, in-front.
;;;                            Added wh-infinitive
;;;                            reference-type: distributive, collective
;;;                            Those for focusing adverbs are in focusing.lisp
;;;                            Added ellipsis-verb, for verb phrase ellipsis,
;;;                            and functions for tag questions
;;;               30 Dec 2026: Added divided-modal: Does Ruth have to open the letter?
;;;                            Ruth doesn't have to open it (not-inside-modal)
;;;                            same-subject compares the verb in front: Must Ruth open the
;;;                            letter and does she close the door?
;;;                            bare-verb: not with a parenthetical in the verb group
;;;                            Added only-persons, words-lost: Ruth and Peter, who are tired
;;;                            Added place-or-passive: This bed was slept in
;;;                            The adverbials of the more Ruth sleeps go to the end
;;;                            Added has-location, role-missing and word-missing:
;;;                            they refuse Ruth is (what?) and the nil letter
;;;                            same-verb and tag-takes-do: Ruth seems to sleep
;;;                            past-with-have, tense-possible: Ruth wants to have slept
;;;                            category-refused, clause-refused, list-refused,
;;;                            adverb-by-default, describer-by-default, how-refused,
;;;                            number-refused: nothing without a category or a word is lost
;;;                            tense-by-tpattern, tense-refused: a tense from
;;;                            (tpattern ((:et :before :st)))
;;; -----------------------------------------------------------------------
;;; FUF - a functional unification-based text generation system. (Ver. 5.4)
;;;
;;; Copyright (c) 1987-2027 by Michael Elhadad.
;;;
;;; Released under the MIT License. See the file LICENSE.
;;; -----------------------------------------------------------------------

(in-package "FUG5")

(defun type-map ()
  "Draw a map of all types segmented in meaningful pages"
  (types-postscript 'tense "tense.map.ps")
  (types-postscript '(mood modality) "mood.map.ps")
  (types-postscript '(participant process-class) "transitivity.map.ps")
  (types-postscript 'semantic-cat "semantic.map.ps")
  (types-postscript '(lexical-cat adv det) "cat.map.ps"))


;; FUNCTIONS FOR CONTROL
;; =====================
;; For (control ...) in the grammar, where path is the current level.

(defun leads-to (constituent path)
  "The absolute path of a constituent, after all the paths on the way"
  (multiple-value-bind (value place missing)
      (gdc *input* (absolute-path constituent path))
    (declare (ignore value))
    (path-append place missing)))

(defun same-place (path1 path2 path)
  "Do two paths lead to the same constituent?
   (control (same-place '{^ scope} '{^ oblique 1} path))"
  (path-equal (leads-to path1 path) (leads-to path2 path)))

(defun by-obj-scoped (path)
  "Is the scope of a passive clause what its by-phrase says?  By whom was the letter opened?
   Not if it is the subject or the attribute: What was opened?   (control (by-obj-scoped path))"
  (and (same-place '{^ scope} '{^ oblique 1} path)
       (not (same-place '{^ scope} '{^ synt-roles subject} path))
       (not (same-place '{^ scope} '{^ synt-roles subj-comp} path))))

(defun agent-in-front (path)
  "Is the first participant of a passive clause its subject or the subject's complement?
   A medal that was struck (agentive no).  The president is John.   (control (agent-in-front path))"
  (or (same-place '{^ oblique 1} '{^ synt-roles subject} path)
      (same-place '{^ oblique 1} '{^ synt-roles subj-comp} path)))

(defun value-in (fd att)
  "The value of att as it is written in fd, a path if it is one"
  (and (consp fd) (consp (car fd)) (second (assoc att fd))))

(defun index-from (np)
  "Where does np have the index of another constituent?
   index:     (index {^5 partic agent index})
   semantics: (semantics ((index {^6 partic agent semantics index})))   nil: it has its own"
  (cond ((path-p (value-in np 'index)) 'index)
	((or (path-p (value-in np 'semantics))
	     (path-p (value-in (value-in np 'semantics) 'index)))
	 'semantics)))

(defun coreferent (np)
  "Does np refer to another constituent?  It has its index, or it is reflexive.
   (control (coreferent #@{^}))"
  (or (index-from np) (eq (value-in np 'case) 'reflexive)))

(defun anaphoric (np)
  "Is np a pronoun with the index of another constituent?   (control (anaphoric #@{^}))
   Not who and which: they are made by the grammar, and always agree."
  (let ((cat (value-in np 'cat)))
    (and (index-from np)
	 (subsume 'pronoun cat)
	 (notany #'(lambda (type) (subsume type cat)) '(relative-pronoun question-pronoun)))))

(defun below (place &rest features)
  "The value under place, an absolute path: (below clause 'process 'lex); nil if it is none"
  (let ((value (gdp *input* (path-append place (make-path :l features)))))
    (if (eq value 'none) nil value)))

(defun index-path (pronoun)
  "The path of the index that the pronoun at this path shares"
  (path-append pronoun (if (eq (index-from (gdp *input* pronoun)) 'index) '{index} '{semantics index})))

(defun shared-index (path)
  "Like index-from, for the pronoun whose control has this path, but nil if the index leads to a
   role that the clause does not have.   (control (eq (shared-index path) 'index))"
  (let ((pronoun (path-butlast path)))
    (and (not (eq (gdp *input* (index-path pronoun)) 'none))
	 (index-from (gdp *input* pronoun)))))

(defun agrees (feature path)
  "Can a pronoun share the gender (or animate) of the constituent whose index it has?  Not if both
   have one and they are different: The ship and her captain.   (control (agrees 'gender path))"
  (let ((pronoun (path-butlast path)))
    (multiple-value-bind (value place missing) (gdc *input* (index-path pronoun))
      (declare (ignore value))
      (let* ((index (path-append place missing))
	     (referent (path-butlast index (if (equal (last (path-l index) 2) '(semantics index)) 2 1)))
	     (own (or (below pronoun feature) (animate-from-gender feature (below pronoun 'gender))))
	     (other (or (below index feature) (below referent feature))))
	(or (null own) (null other) (subsume own other) (subsume other own))))))

(defun animate-from-gender (feature gender)
  "What the gender of a pronoun says about animate, if that is the feature"
  (and gender (eq feature 'animate) (if (eq gender 'neuter) 'no 'yes)))

(defun non-finite-verb (ending mood)
  "Does a verb group with this ending have no finite verb?  To open, opening, (that Ruth) open.
   In spite of its ending the imperative is negated like a finite verb: do not open."
  (and ending (not (eq ending 'none)) (not (eq mood 'imperative))))

(defun says-past (tense)
  "Does what this tense says lie in the past?   slept, was sleeping, has slept, had slept, was going to sleep"
  (some #'(lambda (name) (subsume name tense))
	'(past present-perfect past-perfect past-progressive tense-10 tense-13 tense-16 tense-17 tense-19 tense-22
	  tense-23 tense-25 tense-26 tense-28 tense-31 tense-32 tense-34 tense-35)))

(defun in-past (place)
  "Is this absolute path in a clause that is past?   sleep in: Ruth wanted to sleep, Ruth wanted to try to sleep
   The nearest clause decides that has a finite verb, or an infinitive with a past of its own."
  (unless (path-null place)
    (let* ((outer (path-butlast place)) (tense (below outer 'tense)))
      (cond ((not (consp (below outer 'process))) (in-past outer))
	    ((says-past tense) t)
	    ((subsume 'non-finite (below outer 'mood)) (in-past outer))))))

(defun past-with-have (path)
  "Must this verb group say its past with have, as after a modal?  It has no finite verb, and nothing around it is past.
   Ruth wants to have slept.   Having slept, she opens the letter.
   But in a clause that is past the same past is said already:   Ruth wanted to sleep.   For what was earlier
   there is (tense past-perfect):   Ruth wanted to have slept.
   (control (past-with-have path))"
  (let* ((clause (path-butlast (leads-to '{^} path))) (mood (below clause 'mood)))
    (and (or (subsume 'present-participle mood) (subsume 'infinitive mood))
	 (not (in-past clause)))))

(defun tense-possible (path)
  "Can a clause without a finite verb have this tense?   *Ruth wants will sleep   *She likes being sleeping
   (control (tense-possible path))"
  (let* ((clause (leads-to '{^} path)) (mood (below clause 'mood)) (tense (below clause 'tense)))
    (flet ((is (&rest names) (some #'(lambda (name) (subsume name tense)) names)))
      (cond ((null tense) t)
	    ;; Its will is another verb than that of the infinitive
	    ((is 'future 'future-perfect 'future-progressive 'tense-12 'tense-15 'tense-18 'tense-21 'tense-24 'tense-27
		 'tense-30 'tense-33 'tense-36)
	     nil)
	    ((eq mood 'imperative) (is 'present 'present-perfect 'present-progressive 'tense-17))
	    ((eq mood 'present-participle)
	     (is 'present 'past 'present-perfect 'past-perfect 'past-progressive 'tense-16 'tense-17))
	    (t t)))))

(defun given-tpattern (constituent)
  "Two values, for a clause or a verb group: the temporal pattern in the input, there or in its process, and its aspect"
  (let ((pattern (below constituent 'tpattern)) (inner (below constituent 'process 'tpattern)))
    (values (if (and pattern inner) (tpattern-unify pattern inner) (or pattern inner))
	    (or (below constituent 'aspect) (below constituent 'process 'aspect)))))

(defun tense-by-tpattern (path)
  "The tense for a temporal pattern, if no tense is given:   (tpattern ((:et :before :st)))   Ruth read the letter.
   For the feature (tense #(external tense-by-tpattern))"
  (let ((constituent (leads-to (path-butlast path) nil)))
    (multiple-value-bind (pattern aspect) (given-tpattern constituent)
      (when (and (consp pattern)
		 (null (below constituent 'tense))
		 (null (below constituent 'process 'tense)))
	(find-tense pattern (or aspect 'event))))))

(defun tense-refused (path)
  "Yes if no tense can say the temporal pattern and the aspect of a clause, or not the tense that is given.
   *(tense past) (tpattern ((:st :precedes :et)))   *(tense present-progressive) (aspect stative)
   For the feature (tense-refused #(external tense-refused))"
  (let* ((clause (leads-to (path-butlast path) nil))
	 (tense (or (below clause 'tense) (below clause 'process 'tense))))
    (multiple-value-bind (pattern aspect) (given-tpattern clause)
      (if (and (or pattern aspect)
	       (or (eq pattern :fail)
		   (if tense
		       (not (tense-says tense pattern (or aspect 'event)))
		     (and pattern (not (find-tense pattern (or aspect 'event)))))))
	  'yes
	'none))))

(defun starts-with-displaced (mood)
  "Does a clause with this mood start with a displaced constituent?
   where Ruth slept, the garden in which Ruth slept.  Not: did Ruth sleep"
  (some #'(lambda (type) (subsume type mood)) '(wh wh-nominal wh-infinitive relative)))

(defun deciding-conjunct (complex path)
  "Which conjunct gives a complex noun phrase its number and person?
   all:    Ruth and her sister are tired.
   last:   Ruth or her sisters are tired.  Ruth or I am tired.
   first:  Ruth, my sister, is tired.  Ruth as well as her sisters is tired.
   none:   It is not a noun phrase, or its number is given.
   (control (eq (deciding-conjunct '{^} path) 'last))"
  (let* ((complex (absolute-path complex path))
	 (conjunction (below complex 'conjunction 'lex)))
    (cond ((not (or (subsume 'np (below complex 'cat))
		    (subsume 'partitive (below complex 'cat))))
	   'none)
	  ((below complex 'number) 'none)
	  ((eq (below complex 'complex) 'apposition) 'first)
	  ((member conjunction '(nil "and" "&" ",") :test #'equal) 'all)
	  ((member conjunction '("as well as" "rather than" "but not") :test #'equal) 'first)
	  (t 'last))))

(defun person-of-pronoun (np)
  "Is the noun phrase at this absolute path the gap of I or you?   I, who am tired, slept
   (control (person-of-pronoun (leads-to '{^} path)))"
  (and (below np 'gap) (or (subsume 'first (below np 'person)) (subsume 'second (below np 'person)))))

(defun joint-person (complex path)
  "The person of noun phrases joined by and.  first: Ruth and I (we); second: Ruth and you (you);
   nil: all are third, or the person of the complex is given.
   (control (eq (joint-person '{^} path) 'first))"
  (let ((complex (absolute-path complex path)))
    (if (not (below complex 'person))
	(flet ((some-conjunct (person)
		 (do ((list (path-extend complex 'distinct) (path-extend list 'cdr)))
		     ((not (consp (below list 'car))) nil)
		   (if (subsume person (below list 'car 'person)) (return t)))))
	  (cond ((some-conjunct 'first) 'first)
		((some-conjunct 'second) 'second))))))


(defun person-inside (np path)
  "Is there a person in np: a conjunction, an apposition, a partitive or a prepositional phrase?
   Ruth and Peter opened the letter, two of the nurses opened it.   Who opened the letter?
   nil if np itself says whether it is animate.   (control (person-inside '{^ scope} path))"
  (labels ((is (value place feature) (subsume value (below place feature)))
	   (person (place)
	     (if (below place 'animate)
		 (is 'yes place 'animate)
	       (or (is 'masculine place 'gender) (is 'feminine place 'gender)
		   (is 'first place 'person) (is 'second place 'person)
		   (is 'compound-proper place 'cat)
		   (inside place))))
	   (inside (place)
	     (cond ((below place 'complex)
		    (do ((list (path-extend place 'distinct) (path-extend list 'cdr)))
			((not (consp (below list 'car))) nil)
		      (if (person (path-extend list 'car)) (return t))))
		   ((is 'partitive place 'cat) (person (path-extend place 'part-of)))
		   ((is 'pp place 'cat) (person (path-extend place 'np))))))
    (let ((np (absolute-path np path)))
      (and (not (below np 'animate)) (inside np)))))


(defun members (complex)
  "The absolute paths of the members of a conjunction or an apposition"
  (do ((list (path-extend complex 'distinct) (path-extend list 'cdr))
       (members nil))
      ((not (consp (below list 'car))) (nreverse members))
    (push (path-extend list 'car) members)))

(defun only-persons (np)
  "Is what is at this absolute path a person, or are they all persons?   Ruth and Peter, who are tired
   Not: Ruth and her letter, which were in the garden   An apposition is what its first member is."
  (flet ((is (value feature) (subsume value (below np feature))))
    (let ((members (members np)))
      (cond ((below np 'animate) (is 'yes 'animate))
	    ((eq (below np 'complex) 'apposition) (and members (only-persons (first members))))
	    ((below np 'complex) (and members (every #'only-persons members)))
	    ((is 'partitive 'cat) (only-persons (path-extend np 'part-of)))
	    (t (or (is 'masculine 'gender) (is 'feminine 'gender) (is 'first 'person) (is 'second 'person)
		   (is 'compound-proper 'cat)))))))

(defun only-names (np)
  "Ruth and Peter"
  (let ((members (members np)))
    (if members
	(every #'only-names members)
      (subsume 'proper (or (below np 'cat) 'common)))))

(defvar *words-of-one*
  '((np determiner possessor possessive describer classifier cardinal ordinal fraction multiplier adverb definite distance
	total selective interrogative partitive quantitative exact orientation evaluative status degree comparative
	superlative evaluation reference-polarity reference lex (head lex) (head complex))
    (np-head determiner possessor describer classifier cardinal ordinal adverb qualifier)
    (pp adverb describer classifier modifier qualifier)
    (ap adverb describer classifier modifier intensifier qualifier comparative superlative inflected polarity)
    (adv describer classifier modifier intensifier qualifier comparative superlative))
  "What a noun phrase and other phrases can have, but not a conjunction of them.  Not head: the grammar adds an empty
   one in one of Ruth and Peter")

(defun words-lost (path)
  "Does the input give a conjunction or an apposition something that belongs in its members?   my king and my queen,
   not (possessor ...) in the conjunction.  For the whole there are conjoined nouns in the head: my king and queen
   (control (words-lost path))"
  (let* ((complex (leads-to '{^} path)) (cat (below complex 'cat))
	 (features (cdr (find-if #'(lambda (words) (or (subsume (car words) cat)
						       (and (eq (car words) 'np) (subsume 'partitive cat))))
				 *words-of-one*))))
    (flet ((given (place features) (some #'(lambda (feature) (apply #'below place (if (consp feature) feature (list feature)))) features)))
      (or (given complex features)
	  ;; king and queen: (determiner none) belongs in the members too
	  (and (subsume 'np cat) (eq (gdp *input* (path-extend complex 'determiner)) 'none))
	  ;; the king of England and queen
	  (and (subsume 'np-head cat)
	       (some #'(lambda (member) (given member (set-difference features '(describer classifier))))
		     (members complex)))))))

(defun question-word (np)
  "Which part of the noun phrase at this absolute path asks, if it has (interrogative yes)?
   quantifier   how many letters, how much of the butter: with (quantitative yes) or features like those of many
   pre-det      which of the letters, which of them: with (partitive yes)
   determiner   which letter, whose letter, and which few letters with (selective yes)
   (control (eq (question-word (leads-to '{^} path)) 'quantifier))"
  (flet ((given (feature) (below np feature))
	 (yes (feature) (eq (below np feature) 'yes)))
    (cond ((not (or (yes 'interrogative) (eq (below np 'reference 'interrogative) 'yes))) nil)
	  ((and (or (yes 'quantitative) (given 'orientation) (given 'degree) (yes 'comparative))
		(not (given 'cardinal))
		(not (given 'selective))
		(or (yes 'partitive) (not (or (yes 'possessive) (given 'possessor)))))
	   'quantifier)
	  ((yes 'partitive) 'pre-det)
	  (t 'determiner))))

(defun counts-several (path)
  "Does this noun phrase have a quantifier that counts, but no number?  Then it is plural: few letters, most letters,
   all of the letters.
   (control (counts-several path))"
  (let ((np (leads-to '{^} path)))
    (flet ((given (feature) (below np feature)))
      (and (not (given 'number)) (not (given 'cardinal)) (not (eq (given 'countable) 'no))
	   (not (one-name np))
	   (or (eq (given 'quantitative) 'yes) (given 'orientation) (given 'comparative)
	       (given 'superlative) (given 'evaluative)
	       (and (eq (given 'partitive) 'yes) (or (given 'total) (eq (given 'selective) 'yes))
		    ;; all of it, none of it, but: neither of them
		    (or (not (subsume 'pronoun (given 'cat))) (subsume 'dual (given 'reference-number)))))))))

(defun one-name (np)
  "Does the name at this absolute path stand for one thing, of which something is a part?  Most of Paris, but: most
   of my Ruths, some other Smiths."
  (and (subsume 'proper (below np 'cat)) (eq (below np 'partitive) 'yes) (not (eq (below np 'definite) 'no))
       (notany #'(lambda (feature) (below np feature)) '(number cardinal possessor distance status describer))))

(defun number-first (path)
  "In this determiner, does the status follow the number?  Two other letters, how many other letters: if it is
   indefinite.  But: the other two letters, which other two letters.
   (control (number-first path))"
  (let ((determiner (leads-to '{^} path)))
    (and (below determiner 'status) (eq (below determiner 'definite) 'no))))

(defun has-location (path)
  "Can this locative clause have a location?  Ruth is in the garden.   Not: There was a letter.  It rained.  The
   party was on Monday (a time).   (control (has-location path))"
  (let ((type (below (leads-to '{^} path) 'process-type)))
    (notany #'(lambda (other) (subsume other type)) '(existential natural-phenom temporal))))

(defun role-missing (path)
  "Does the input of this relational clause leave out what the relation needs?  Ruth is (what?), Ruth made Peter
   (what?), Ruth gave Peter (what?).   Not if it is the scope of a question or a relative clause, of this clause or
   one around it, or controlled: How is Ruth?  Where does Dan think Ruth is?  What love is
   Nor with (verb-phrase-ellipsis yes): Peter was too.   (control (not (role-missing path)))"
  (let* ((clause (leads-to '{^} path))
	 (type (below clause 'process-type))
	 (composite (subsume 'composite type))
	 (relation (if composite (below clause 'process 'relation-type) type)))
    (labels ((scope-of (place)
	       (some #'(lambda (n)
			 (let ((around (path-butlast clause n)))
			   (or (path-equal (place-below around 'scope) place)
			       (path-equal (place-below around 'controlled) place))))
		     (loop for n from 0 to (path-len clause) collect n)))
	     (said (role)
	       (or (below clause 'partic role)
		   (scope-of (place-below clause 'partic role)))))
      (cond ((or (null relation) (subsume 'existential relation) (subsume 'natural-phenom relation)
		 (eq (below clause 'verb-phrase-ellipsis) 'yes))
	     nil)
	    ((or (subsume 'ascriptive relation) (subsume 'locative relation))
	     (notany #'said '(attribute identifier location time)))
	    ((and composite (subsume 'possessive relation))
	     (notany #'said '(possessed attribute)))))))

(defun word-missing (path)
  "Is there no word (lex) for this constituent, although it is said?   The linearizer would say nil: the nil letter.
   Not in a gap: How is Ruth?   For the control in the category of a word:
   (control (not (word-missing path)))"
  (let ((word (leads-to '{^} path)))
    (and (not (below word 'lex))
	 (is-said word)
	 (is-said (path-butlast word)))))

(defun number-refused (path)
  "Yes for a cardinal or ordinal that is said and has no number and no word.   It would be <unknown-number>.
   For the feature (category-refused #(external number-refused))"
  (let ((number (leads-to '{^} path)))
    (if (or (numberp (below number 'value))
	    (stringp (below number 'value))
	    (stringp (below number 'lex))
	    (not (is-said number)))
	'none
      'yes)))

(defun category-refused (path)
  "Yes for a constituent without a category, or with (cat clause), that has nothing of a clause.   The clause is the
   first category that the grammar tries, and one with nothing in it is it is:  Ruth opened it's the letter.
   For the feature (category-refused #(external category-refused))"
  (let* ((constituent (leads-to (path-butlast path) nil)) (cat (below constituent 'cat)))
    (if (and (or (null cat) (subsume cat 'simple-clause))
	     (notany #'(lambda (feature) (below constituent feature))
		     '(process proc verb participants partic lexical-roles lex-roles circumstances circum
		       predicate-modifiers pred-modif oblique synt-roles complex))
	     (is-said constituent))
	'yes
      'none)))

(defun clause-refused (path)
  "Yes for something with a process in the place of a noun phrase: its words would be lost.   It is a clause without a
   category, for which the grammar takes a noun phrase:  Ruth knows it.
   For the feature (category-refused #(external clause-refused))"
  (let ((constituent (leads-to (path-butlast path) nil)))
    (if (some #'(lambda (feature) (consp (below constituent feature))) '(process proc partic participants))
	'yes
      'none)))

(defun list-refused (path)
  "Yes for an empty list, and for a conjunction without a category:  as a list it would have no and, Ruth slept Peter
   slept.   For the feature (category-refused #(external list-refused))"
  (let ((list (leads-to (path-butlast path) nil)))
    (if (or (below list 'complex)
	    (and (not (below list 'distinct)) (not (below list 'elements)) (is-said list)))
	'yes
      'none)))

(defun word-refused (path)
  "Yes for a word or a phrase that is said and has no lex.   (category-refused #(external word-refused))"
  (if (word-missing path) 'yes 'none))

(defun adjective-refused (path)
  "The same, and yes for an adjective with something of a phrase:  (cat adj) (modifier ((lex \"very\")))
   For the feature (category-refused #(external adjective-refused))"
  (if (or (word-missing path) (has-of-phrase (leads-to '{^} path))) 'yes 'none))

(defun adverb-by-default (path)
  "The category of an adverb that has none: only the letter, with (focusing-adverb ((lex \"only\")))
   For a feature like (focusing-adverb #(external adverb-by-default)).  As a function it does not lengthen the search."
  (let* ((adverb (leads-to path nil)) (value (gdp *input* adverb)))
    (and (consp value) (null (below adverb 'cat)) (null (below adverb 'complex))
	 '((cat adv)))))

(defparameter *of-phrase*
  '(modifier adverb focusing-adverb classifier intensifier post-modifier qualifier comparison)
  "What an adjective phrase has, and an adjective, which is one word, has not")

(defun has-of-phrase (word)
  "Does the adjective at this absolute path have something of a phrase?   very tired, more tired, older
   The head of a phrase has comparative and superlative from it."
  (or (some #'(lambda (feature) (below word feature)) *of-phrase*)
      (and (not (eq (car (path-last word)) 'head))
	   (some #'(lambda (feature) (subsume 'yes (below word feature))) '(comparative superlative)))))

(defun how-refused (path)
  "Yes if how would take the place of another word: *How very tired is Ruth?
   For the feature (modifier-refused #(external how-refused)) of a clause"
  (let ((scoper (place-below (leads-to (path-butlast path) nil) 'scoper)))
    (if (or (some #'(lambda (feature) (below scoper feature)) '(modifier adverb focusing-adverb post-modifier))
	    (some #'(lambda (feature) (subsume 'yes (below scoper feature))) '(comparative superlative)))
	'yes
      'none)))

(defun describer-by-default (path)
  "The category of a describer that has none: a very tired nurse, with (describer ((lex \"tired\") (modifier ...)))
   For the feature (cat #(external describer-by-default))"
  (let ((describer (leads-to (path-butlast path) nil)))
    (and (null (below describer 'cat))
	 (has-of-phrase describer)
	 'ap)))

(defun one-or-mass (path)
  "Does a quantifier in this noun phrase measure one thing, and not count several?
   much butter, much of it, much of the letter: (countable no), or (number singular) with (partitive yes)
   (control (one-or-mass path))"
  (let ((np (leads-to '{^} path)))
    (or (eq (below np 'countable) 'no)
	(and (eq (below np 'number) 'singular) (eq (below np 'partitive) 'yes)))))

(defun part-of-one (path)
  "Is a part of one thing measured?  Most of the letter, all of the letter, little of it: (number singular) with
   (partitive yes) and a quantifier or total.  A name without a number is one thing: most of Paris.
   (control (part-of-one path))"
  (let ((np (leads-to '{^} path)))
    (and (or (eq (below np 'number) 'singular) (one-name np))
	 (eq (below np 'partitive) 'yes) (not (below np 'countable))
	 (some #'(lambda (feature) (below np feature)) '(total orientation comparative superlative evaluative)))))

(defun partial-of (path)
  "Does this noun phrase have some, any or either, but only of what it says?  Some of the letters, any of them, with
   (selective yes) and (partitive yes).   (control (partial-of path))"
  (let ((np (leads-to '{^} path)))
    (flet ((is (value feature) (eq (below np feature) value)))
      (and (is 'yes 'partitive) (is 'yes 'selective) (not (is 'yes 'interrogative)) (not (below np 'total))
	   (notany #'(lambda (feature) (below np feature))
		   '(cardinal orientation comparative superlative evaluative fraction))))))

(defun stands-alone (path)
  "Is this determiner the only word before a noun that is not said?  Mine, none, none of the letters, all of them.
   But: my two, my old, no other.   (control (stands-alone path))"
  (let ((np (leads-to '{^2} path)))
    (and (eq (below np 'head 'gap) 'yes)
	 (notany #'(lambda (feature) (below np feature)) '(describer classifier cardinal ordinal status)))))

(defun definite-after-of (path)
  "Is this noun phrase indefinite, but not what follows its of?  Some of the letters, enough of my letters,
   which of them, with (partitive yes) and (definite no).  If not: a lot of letters, a small number of letters.
   (control (definite-after-of path))"
  (let ((np (leads-to '{^} path)))
    (flet ((is (value feature) (eq (below np feature) value)))
      (and (is 'yes 'partitive) (is 'no 'definite)
	   (or (is 'yes 'interrogative) (is 'yes 'selective) (below np 'total) (is 'yes 'comparative) (is 'yes 'superlative)
	       (is 'yes 'evaluative) (and (is '+ 'orientation) (not (is '+ 'degree)))
	       (below np 'possessor) (below np 'distance) (subsume 'pronoun (below np 'cat)))))))

(defun prepositional (place)
  "Is one prepositional phrase at this absolute path?  Its category can come later than its noun phrase:
   To which nurse did Peter give the letter?   (control (prepositional (leads-to '{^ scoper} path)))"
  (and (not (below place 'complex))
       (or (subsume 'pp (below place 'cat)) (consp (below place 'np)))))

(defun relative-part (place)
  "Where in the phrase at this absolute path is a relative pronoun?  A list of features, or nil:
   (part-of) two of whom, (qualifier np) the author of which, (possessor) whose letter; with np in front of it if
   the phrase is a prepositional phrase: (np part-of) to two of whom
   (control (relative-part (leads-to '{^ scoper} path)))"
  (let ((np (if (prepositional place) '(np))))
    (find-if #'(lambda (part) (subsume 'relative-pronoun (apply #'below place (append part '(cat)))))
	     (mapcar #'(lambda (part) (append np part)) '((part-of) (qualifier np) (possessor))))))

(defun preposition-to-add (synt-funct question-embedded preposition)
  "Does the question about a noun phrase start with a preposition that its own place does not have?  Only for an
   indirect object: To which nurse does Dan think Peter sent the letter?  (Dan thinks Peter sent the nurse the letter.)
   Not: How many hours did Ruth sleep?
   The last two arguments must be read through scope: question-embedded can be a path to itself, which FUF cuts.
   (control (preposition-to-add #@{^ scoper synt-funct} #@{^ scope question-embedded} #@{^ scope question-prep lex}))"
  (and (eq synt-funct 'iobject) (eq question-embedded 'yes) (stringp preposition)))

(defun has-noun (np)
  "Does the noun phrase at this absolute path have a noun or a name, in lex or in head?
   (control (has-noun (leads-to '{^} path)))"
  (or (below np 'lex) (below np 'head 'lex) (below np 'head 'cat) (below np 'head 'complex)))

(defun needs-determiner (np)
  "Has the noun phrase at this absolute path something that only a determiner says?  By car, but: by the noon train,
   by my car, by two cars, by this train, by which train   (control (needs-determiner (leads-to '{^ np} path)))"
  (or (eq (below np 'definite) 'yes)
      (notevery #'(lambda (feature) (member (below np feature) '(nil no)))
		'(possessor possessive distance total cardinal ordinal orientation comparative superlative evaluative
		  interrogative status selective partitive quantitative fraction multiplier))))

(defun needs-words (np)
  "Has the pronoun or name at this absolute path something that only words before it say?  Some of us, most of Paris.
   Not (partitive yes) alone, or (definite yes).   (control (not (needs-words (leads-to '{^} path))))"
  (some #'(lambda (feature) (not (member (below np feature) '(nil no))))
	'(interrogative total cardinal ordinal orientation comparative superlative evaluative selective status
	  fraction multiplier)))

(defun asks (place &optional headless)
  "Does the constituent at this absolute path ask with words of its own?  Which letter, how many of them, how much,
   which two, whose, in which garden, whose letter, the letter of which nurse, which nurse or doctor; under what.
   (interrogative yes) is in the noun phrase or in a part of it, or a part is a question-pronoun.
   nil if a noun phrase has no noun, number, quantifier or whose: what is said for it then is a pronoun.  Only
   the part in a partitive needs none of them (headless): which of my letters."
  (labels ((is (value place feature) (subsume value (below place feature)))
	   (part (feature &optional headless) (asks-inside (path-extend place feature) headless))
	   (asks-inside (place &optional headless)
	     (and (consp (gdp *input* place)) (or (is 'question-pronoun place 'cat) (asks place headless))))
	   (conjunct (list)
	     (and (consp (below list 'car))
		  (or (asks-inside (path-extend list 'car)) (conjunct (path-extend list 'cdr)))))
	   (words ()
	     (case (question-word place)
	       ((quantifier pre-det) t)
	       (determiner
		(and (not (is 'pronoun place 'cat))
		     (or headless (has-noun place) (below place 'cardinal) (eq (below place 'possessive) 'yes)))))))
    (cond ((below place 'complex) (conjunct (path-extend place 'distinct)))
	  ((prepositional place) (part 'np))
	  ((is 'partitive place 'cat) (or (part 'part t) (part 'part-of)))
	  ((or (null (below place 'cat)) (is 'np place 'cat))
	   (or (words) (part 'possessor) (part 'qualifier))))))

(defun asks-itself (constituent path)
  "Is a constituent under scope the question itself?  Which letter did Ruth open?  In which garden did she sleep?
   If not, a pronoun or an adverb asks for it: What did Ruth open?  Where did she sleep?
   (control (asks-itself '{^ scoper} path))"
  (asks (leads-to constituent path)))


(defun in-front (constituent path)
  "Are the words of a displaced constituent in front, as a question or as a relative marker?  Which letter did Ruth
   open?  The letter, the author of which slept.   (control (in-front '{^} path))"
  (or (asks-itself constituent path) (relative-part (leads-to constituent path))))

(defun asking-part (phrase)
  "Which part of the noun phrase at this absolute path asks, if the phrase does not have (interrogative yes) itself?
   possessor   whose letter, which nurse's letter       qualifier   the letter of which nurse
   part        which two of my letters                  part-of     two of which letters
   (control (eq (asking-part (leads-to '{^} path)) 'possessor))"
  (if (not (question-word phrase))
      (find-if #'(lambda (part)
		   (or (subsume 'question-pronoun (below phrase part 'cat))
		       (asks (path-extend phrase part) (eq part 'part))))
	       '(possessor part part-of qualifier))))


(defun stands-for-preposition (phrase prepositions)
  "Can a marker like where stand for the preposition of this adverbial?  It is one of these prepositions,
   or not given, and the input does not ask for it with (relative-embedded yes).
   (control (stands-for-preposition #@{^} '(\"in\" \"at\" \"on\")))"
  (let ((preposition (value-in (value-in phrase 'prep) 'lex)))
    (and (not (eq (value-in phrase 'relative-embedded) 'yes))
	 (or (null preposition) (member preposition prepositions :test #'equal)))))


;; THE PLACES OF ADVERBIALS in a clause (see adverbial.lisp)

(defun places (&rest kinds)
  "The places for adverbials: in the header, in front, in the middle, at the end, or the final one"
  (mapcan #'(lambda (kind)
	      (copy-list
	       (ecase kind
		 (header '({^ headers 1} {^ headers 2}))
		 (front  '({^ front-adverbial-1} {^ front-adverbial-2}))
		 (middle '({^ pre-adverb} {^ adverb} {^ internal-adverb} {^ post-adverb} {^ mid-adverbial}))
		 (end    '({^ end-adverbial-1} {^ end-adverbial-2} {^ end-adverbial-3} {^ end-adverbial-4}
			   {^ end-adverbial-5}))
		 (final  '({^ final-adverbial})))))
	  kinds))

(defun legal-places (path)
  "Does the input use the places for adverbials as it may?  In a place there is a constituent of its own, or a
   path to a role in the circum of the same clause, and no role is in two places.  Refused are:
   (front-adverbial-1 {^ circum time}) (end-adverbial-1 {^ circum time})          one role in two places
   (circum ((time (... (position front))))) (end-adverbial-1 {^ circum time})
   (end-adverbial-1 {^ partic agent})  (end-adverbial-1 {^ pred-modif manner})    not in circum
   (end-adverbial-1 {^ circum time np})  (end-adverbial-1 {^ circum at-loc})      only a part of a role
   (control (legal-places path))"
  (let ((clause (leads-to '{^} path))
	(circum (leads-to '{^ circum} path))
	(roles nil))
    (dolist (kind '(header front middle end final) t)
      (dolist (place (places kind))
	(let ((constituent (leads-to place path)))
	  (cond ((path-equal constituent (path-append clause (path-cdr place)))) ; its own, or nothing
		((and (path-equal (path-butlast constituent) circum)
		      ;; the old roles are the np of location, origin and destination
		      (not (member (car (path-last constituent)) '(at-loc in-loc on-loc from-loc to-loc)))
		      (not (member constituent roles :test #'path-equal))
		      (member (below constituent 'position) (list nil (if (eq kind 'final) 'end kind))))
		 (push constituent roles))
		(t (return-from legal-places nil))))))))

(defun place-in-clause (role path)
  "Has this adverbial a place already: header, front, middle, end or final?  nil if it has none.
   It has one by the input, or because it is the same constituent as another role.
   (end-adverbial-1 {^ circum time}) in the input: Ruth slept yesterday in the garden.
   (control (eq (place-in-clause '{^ circum time} path) 'front))"
  (find-if #'(lambda (kind)
	       (some #'(lambda (place) (same-place place role path)) (places kind)))
	   '(header front middle end final)))

(defun place-or-passive (role path)
  "Like place-in-clause, but passive for an adverbial whose noun phrase is the subject: This bed was slept in."
  (if (is-passive-phrase role path) 'passive (place-in-clause role path)))

(defun free (place path)
  "Is nothing in this place of the clause yet, not even a path?   (control (free '{^ front-adverbial-2} path))"
  (and (null (gdp *input* (absolute-path place path)))
       (path-equal (leads-to place path)
		   (path-append (leads-to '{^} path) (path-cdr place)))))

(defun free-place (kind path)
  "The first free place of this kind, or nil   (control (eq (free-place 'end path) 'end-adverbial-1))"
  (let ((place (find-if #'(lambda (place) (free place path)) (places kind))))
    (and place (car (path-last place)))))

(defun usual-place (path role)
  "Where does an adverbial of circum go if the input does not say it?  The first one goes to the end, the
   second to the front, the others to the end.  But if the clause starts with a question or a relative
   pronoun, or has a cleft, a topic or inversion, all go to the end:
   In the garden, Ruth slept on Monday.   When did Ruth sleep with Peter in the garden?
   One that a focusing adverb is on goes to the end: Ruth only slept in the garden on Monday.
   (control (eq (usual-place path '{^ circum time}) 'end-adverbial-1))"
  (let ((end (free-place 'end path))
	(front (free-place 'front path)))
    (cond ((null end)			; five at the end: Yesterday, in France, Bo biked south 300 miles ...
	   (if (free '{^ front-adverbial-2} path) 'front-adverbial-2 front))
	  ((eq end 'end-adverbial-1) end)
	  ((in-focus role path) end)
	  ((starts-with-displaced (gdp *input* (absolute-path '{^ mood} path))) end)
	  ((or (has-cleft path) (has-topic path) (has-correlation path) (inversion-in-front path role)) end)
	  ((eq front 'front-adverbial-1) front)
	  (t end))))

(defun last-place (path)
  "Where does the result go if the input does not say it?  Behind all the others."
  (or (free-place 'final path) (free-place 'end path)))


;; ELLIPSIS in conjoined clauses (see ellipsis in complex.lisp)
;; These functions look at finished constituents, given by their place: an absolute path.

(defun every-conjunct (test complex path)
  "Is test true of every conjunct and the one before it?  Only for coordinated constituents:
   A and B, but not: A because B, either A or B
   (control (every-conjunct 'same-verb '{^} path))"
  (let ((complex (absolute-path complex path)))
    (and (member (below complex 'conjunction 'lex) '("and" "or" "but" "than") :test #'equal)
	 (not (below complex 'pre-conj))
	 (do* ((list1 (path-extend complex 'distinct) list2)
	       (list2 (path-extend list1 'cdr) (path-extend list1 'cdr)))
	      ((not (consp (below list2 'car))) t)
	   (if (not (funcall test (path-extend list1 'car) (path-extend list2 'car)))
	       (return nil))))))

(defun same-referent (np1 np2)
  "Do two NPs refer to the same thing?  They do if they are one constituent, share their index,
   or have the same concept in their index."
  (flet ((same (path) (same-place (path-append np1 path) (path-append np2 path) nil)))
    (or (same '{}) (same '{index}) (same '{index concept})
	(and (below np1 'index 'concept)
	     (equal (below np1 'index 'concept) (below np2 'index 'concept))))))

(defun fronted-constituent (clause)
  "Does clause start with a constituent of its own?
   Who opened the letter, what Ruth opened, that Ruth opened the letter; this letter, Ruth opened;
   so did Peter"
  (or (and (below clause 'scope) (not (eq (below clause 'mood) 'yes-no)))
      (is-cleft clause)
      (is-topicalized clause)
      (is-correlated clause)
      (clause-inversion clause)
      (subsume 'bound (below clause 'mood))))

(defun bare-verb (clause)
  "Is nothing said with the verb?  Not: did not open, did open, never opened, only opened"
  (not (or (eq (below clause 'process 'verb-phrase-ellipsis) 'yes)
	   (eq (below clause 'process 'polarity) 'negative)
	   (eq (below clause 'process 'insistence) 'yes)
	   (below clause 'process 'adverb)
	   (below clause 'process 'internal-adverb)
	   (below clause 'process 'parenthetical)
	   (below clause 'process 'focusing-adverb)
	   (below clause 'process 'focusing-over-not)
	   (below clause 'process 'focusing-over-adverb))))

(defun ellipsis-verb (path)
  "What stands for the verb phrase that is left out in this clause?   finite: an auxiliary, also in the imperative
   (Don't!)   infinitive: to   nil if nothing can   (control (eq (ellipsis-verb path) 'finite))"
  (let* ((clause (leads-to '{^} path))
	 (mood (below clause 'mood)))
    (cond ((eq (below clause 'verb-fronted) 'yes) nil)
	  ((or (subsume 'finite mood) (eq mood 'imperative)) 'finite)
	  ((and (subsume 'infinitive mood) (not (subsume 'bare-infinitive mood))) 'infinitive))))

;; TAG QUESTIONS (see tag in mood.lisp)

(defun negative-np (np subject)
  "Does the noun phrase at this absolute path make its clause negative?   no letter, none of them, nobody, not one,
   neither Ruth nor Peter; only in the subject: few letters   Not: a few letters, a letter with no name"
  (flet ((word-in (words &rest features)
	   (member (apply #'below np features) words :test #'equalp))
	 (sign (sign feature)
	   (or (subsume sign (below np feature)) (subsume sign (below np 'determiner feature)))))
    (cond ((below np 'prep) (negative-np (place-below np 'np) subject))
	  ((consp (below np 'part)) (negative-np (place-below np 'part) subject))
	  (t (or (sign '- 'total)
		 (word-in '("nobody" "nothing" "none" "neither" "no one" "nowhere") 'lex)
		 (word-in '("no" "none" "neither") 'determiner 'lex)
		 (word-in '("no" "none" "neither") 'determiner 'det 'lex)
		 (word-in '("neither") 'pre-conj 'lex)
		 (member "not" (words-in (place-below np 'adverb)) :test #'equalp)
		 (and subject
		      (sign '- 'orientation)
		      (not (sign 'open 'system))	; a small number of letters
		      (notany #'(lambda (feature) (sign 'yes feature))
			      '(comparative superlative evaluative))))))))

(defun negative-statement (clause)
  "Is this clause negative for the tag after it?   Ruth didn't sleep, did she?   She hardly ever slept, did she?
   Nobody slept, did they?   Ruth opened nothing, did she?   It wasn't Ruth who slept, was it?"
  (if (is-cleft clause)
      (or (eq (below clause 'cleft 'polarity) 'negative)
	  (negative-np (place-below clause 'cleft 'on) t))
    (negative-clause clause)))

(defun negative-clause (clause)
  (or (negation-of clause)
      (negative-in-front clause)
      (some #'(lambda (place)
		(intersection '("never" "hardly" "hardly ever" "scarcely" "barely" "rarely" "seldom" "no longer")
			      (words-in place) :test #'equalp))
	    (append (mapcar #'(lambda (place) (place-below clause (car (path-last place)))) (places 'middle))
		    (list (place-below clause 'circumstances 'frequency)
			  (place-below clause 'focusing-1)
			  (place-below clause 'focusing-2)
			  (place-below clause 'focusing-3))))
      (some #'(lambda (role) (negative-np (place-below clause 'synt-roles role) (eq role 'subject)))
	    '(subject object iobject subj-comp obj-comp dative by-obj))))

(defun has-tag (path)
  "(control (has-tag path))"
  (not (member (below (leads-to '{^} path) 'tag) '(nil no))))

(defun tag-words (clause)
  "Is the tag given in words?   (tag ((lex \"right\")))"
  (or (below clause 'tag 'lex) (below clause 'tag 'cat)))

(defun last-conjunct (place)
  "Is this constituent the last one of its conjunction, or in none?"
  (let ((list (path-butlast place)))
    (not (and (eq (car (path-last place)) 'car)
	      (consp (below list 'cdr 'car))))))

(defun tag-possible (path)
  "Can the clause have the tag that is given?  After a statement or a command, and at its end.  No tag with the same
   polarity if that is negative: *Ruth didn't sleep, didn't she?   (control (tag-possible path))"
  (let ((clause (leads-to '{^} path)))
    (and (or (eq (below clause 'mood) 'declarative) (eq (below clause 'mood) 'imperative))
	 (last-conjunct clause)
	 (or (tag-words clause)
	     (eq (below clause 'tag) 'yes)
	     (and (eq (below clause 'tag) 'same) (not (negative-statement clause)))))))

(defun negative-tag (path)
  "Ruth slept, didn't she?   (control (negative-tag path))"
  (let ((clause (leads-to '{^} path)))
    (and (eq (below clause 'tag) 'yes) (not (negative-statement clause)))))

(defun tag-subject (path)
  "What is the subject of the tag?   (control (eq (tag-subject path) 'same))
   you        Open the letter, will you?
   there      There was a letter, wasn't there?
   they       Everyone slept, didn't they?   Neither Ruth nor Peter slept, did they?
   it         That Ruth slept is good, isn't it?   Nothing was opened, was it?
   this       This is a letter, isn't it?   These are letters, aren't they?
   same       a pronoun for the subject: Ruth slept, didn't she?"
  (let* ((clause (leads-to '{^} path))
	 (subject (place-below clause 'synt-roles 'subject))
	 (cat (below subject 'cat)))
    (flet ((word (&rest words) (member (below subject 'lex) words :test #'equalp)))
      (cond ((eq (below clause 'mood) 'imperative) 'you)
	    ((is-cleft clause) 'it)
	    ((subsume 'existential (below clause 'process-type)) 'there)
	    ((word "everyone" "everybody" "someone" "somebody" "anyone" "anybody" "no one" "nobody") 'they)
	    ((and (member (below subject 'conjunction 'lex) '("or" "nor") :test #'equalp)
		  (not (joint-person subject nil)))
	     'they)
	    ((or (word "everything" "something" "anything" "nothing")
		 (subsume 'natural-phenom (below clause 'process-type))
		 (some #'(lambda (type) (subsume type cat)) '(clause pp ap adv)))
	     'it)
	    ((subsume 'demonstrative-pronoun cat) 'this)
	    (t 'same)))))

(defun tag-takes-do (path)
  "Ruth slept, didn't she?   Ruth has a letter, doesn't she?   For the control in a verb group"
  (let ((verb (leads-to '{^} path)))
    (and (not (stringp (below verb 'aux 'lex)))
	 (eq (below verb 'simple) 'yes)
	 (not (equal (below verb 'event 'lex) "be"))
	 (or (not (eq (below verb 'event-voice) 'passive)) (eq (below verb 'event-copula) 'yes)))))

(defun several-words (word)
  (and (stringp word) (find #\space word)))

(defun divided-modal (words)
  "Two values for a modal of several words: the auxiliary that can stand before the subject, and the rest.
   is going to: is, going to   will have to: will, have to   had better: had, better   ought to: ought, to
   has to: does, have to       had to: did, have to          used to: did, use to      needs to: does, need to"
  (let* ((space (position #\space words))
	 (first (string-downcase (subseq words 0 space)))
	 (rest (string-left-trim " " (subseq words space))))
    (flet ((ends (end) (let ((start (- (length first) (length end))))
			 (and (plusp start) (string= first end :start1 start))))
	   (with (verb) (concatenate 'string verb " " rest)))
      (cond ((or (member first '("am" "is" "are" "was" "were" "can" "could" "may" "might" "must" "shall" "should"
				 "will" "would" "ought")
			 :test #'string=)
		 (member rest '("better" "best" "got to") :test #'string-equal))
	     (values first rest))
	    ((string= first "had") (values "did" (with "have")))
	    ((string= first "has") (values "does" (with "have")))
	    ((string= first "used") (values "did" (with "use")))
	    ((ends "ed") (values "did" (with (subseq first 0 (- (length first) 2)))))
	    ((ends "s") (values "does" (with (subseq first 0 (1- (length first))))))
	    (t (values "do" (with first)))))))

(defun tag-auxiliary (path)
  "For (tag-aux ((lex #(external tag-auxiliary)))): the auxiliary for a modal of several words, as it is given.
   is going to: isn't she   has to: doesn't she   ought to: shouldn't she   had better: hadn't she"
  (let ((first (divided-modal (modal-of (path-butlast path 2)))))
    (if (string= first "ought") "should" first)))

(defun modal-of (verb)
  (let ((epistemic (below verb 'epistemic-modality)))
    (if (stringp epistemic) epistemic (below verb 'deontic-modality))))

(defun modal-is-divided (path)
  "Is it a modal of several words, in a question, with inversion or in the negative?
   (control (modal-is-divided path))"
  (let ((verb (leads-to '{^} path)))
    (and (divided verb) t)))

(defun divided (verb)
  (and (several-words (modal-of verb))
       (or (not (member (below verb 'interrogative) '(nil none)))
	   (not-inside-modal verb))))

(defun not-inside-modal (verb)
  "Ruth doesn't have to open the letter.   Ruth isn't going to open it.   Ruth ought not to open it.
   But after the whole modal: Ruth had better not open it.   Ruth would rather not open it."
  (let* ((modal (modal-of verb))
	 (start (and (several-words modal) (- (length modal) 3))))
    (and start
	 (plusp start)
	 (subsume 'negative (below verb 'polarity))
	 (string-equal " to" modal :start2 start))))

(defun modal-waits (path)
  "Does it depend on the scope if the modal is divided?   Does Ruth have to open the letter?   Who has to open it?
   But: Who doesn't have to open it?   (control (modal-waits path))"
  (let ((verb (leads-to '{^} path)))
    (and (subsume 'wh (below verb 'interrogative))
	 (not (not-inside-modal verb)))))

(defun modal-given (path)
  "For (aux ((lex #(external modal-given)))): Who has to open the letter?"
  (modal-of (path-butlast path 2)))

(defun modal-in-front (path)
  "For (aux ((lex #(external modal-in-front)))): Does Ruth have to open the letter?   Is Ruth going to open it?"
  (values (divided-modal (modal-of (path-butlast path 2)))))

(defun modal-after-subject (path)
  "For (modal-rest ((lex #(external modal-after-subject)))): Does Ruth have to open the letter?"
  (nth-value 1 (divided-modal (modal-of (path-butlast path 2)))))

(defun informal (place)
  "Is the constituent at this absolute path informal?  It, or the nearest one around it that has a formality, says so."
  (let* ((arcs (path-l place))
	 (formality (loop for n from (length arcs) downto 0
			  for value = (below (make-path :l (subseq arcs 0 n)) 'formality)
			  when value return value)))
    (subsume 'informal (or formality *formality*))))

(defun not-contracted (path)
  "didn't she, but: must she not, and with (formality formal): did she not   For the control in a tag question"
  (let* ((tag (leads-to '{^} path))
	 (word (below tag 'aux 'lex)))
    (and (informal tag)
	 (or (member word '("be" "do" "have") :test #'equal)
	     (assoc word *negative-contractions* :test #'equal))
	 t)))


(defun new-complements (clause1 clause2)
  "Does clause2 have the same complements as clause1, and something new in all of them?
   Ruth opened the letter and Peter the door.   Ruth slept on Monday and Peter on Tuesday.
   Not: Ruth opened the letter and the door opened.   Ruth slept and Peter slept.
        Ruth opened the letter and Peter opened it."
  (flet ((adverbial (clause)
	   (some #'(lambda (place) (below clause (car (path-last place)))) (places 'end 'final)))
	 (new (role1 role2)
	   (cond ((below role2 'gap) t)
		 ((subsume 'personal-pronoun (below role2 'cat)) nil)
		 ((same-referent role1 role2) nil)
		 ((below role2 'np) (not (equal (below role1 'np 'lex) (below role2 'np 'lex))))
		 ((below role2 'lex) (not (equal (below role1 'lex) (below role2 'lex))))
		 (t t))))
    (let ((found (adverbial clause2)))
      (and (eq (null (adverbial clause1)) (null (adverbial clause2)))
	   (dolist (role '(object iobject subj-comp obj-comp dative by-obj) found)
	     (let ((role1 (path-append clause1 (make-path :l (list 'synt-roles role))))
		   (role2 (path-append clause2 (make-path :l (list 'synt-roles role)))))
	       (cond ((and (null (below role1)) (null (below role2))))
		     ((and (below role1) (below role2) (new role1 role2)) (setf found t))
		     (t (return nil)))))))))

(defun same-verb (clause1 clause2)
  "Can the verb of clause2 be left out, because it is the one of clause1?
   Ruth opened the letter and Peter the door."
  (and (below clause1 'process 'lex)
       (equal (below clause1 'mood) (below clause2 'mood))
       (every #'(lambda (feature)
		  (equal (below clause1 'process feature) (below clause2 'process feature)))
	      '(lex particle voice tense epistemic-modality deontic-modality))
       (same-raising clause1 clause2)
       ;; *The letter was looked at by Ruth and for by Peter.
       (equal (below clause1 'preposition-after-verb 'lex) (below clause2 'preposition-after-verb 'lex))
       (bare-verb clause1)
       (bare-verb clause2)
       (not (fronted-constituent clause1))
       (not (fronted-constituent clause2))
       (new-complements clause1 clause2)
       ;; Ruth gave Peter a book and Ann a pen, but not: Ruth gave Peter a book and Dan Ann a pen
       (or (not (below clause2 'synt-roles 'iobject))
	   (same-subject clause1 clause2))))

(defun front-verb (clause)
  "Two values: the verb that a question has before its subject, and the rest of a modal of several words.  When
   ellipsis is decided, fronted-aux does not have the word yet.
   Must Ruth open the letter and does she close the door?   Not: Must Ruth open the letter and close the door?"
  (let ((verb (path-append clause '{process})))
    (cond ((divided verb) (divided-modal (modal-of verb)))
	  ((below verb 'aux 'lex))
	  ((below verb 'have-1 'lex))
	  ((some #'(lambda (be) (below verb be 'lex)) '(beg be-1 be-2)))
	  ((equal (below verb 'event 'lex) "be") "be")
	  (t "do"))))

(defun same-modal-rest (clause1 clause2)
  "Does Ruth have to open the letter and close the door?   But: Does Ruth have to open it and need to close it?"
  (let ((rest (nth-value 1 (front-verb clause1))))
    (and rest
	 (eq (below clause2 'mood) 'yes-no)
	 (equal rest (nth-value 1 (front-verb clause2))))))

(defun same-subject (clause1 clause2)
  "Can the subject of clause2 be left out, because it is the one of clause1?
   Ruth opened the letter and closed the door."
  (let ((np1 (path-append clause1 '{synt-roles subject}))
	(np2 (path-append clause2 '{synt-roles subject})))
    (and (below np1 'cat)
	 (below np2 'cat)
	 (not (fronted-constituent clause1))
	 (not (fronted-constituent clause2))
	 ;; Ruth opened the letter and only Ruth closed the door.
	 (not (below np2 'focusing-adverb))
	 (not (below np2 'focusing-after))
	 (or (and (same-referent np1 np2)
		  ;; One constituent is said in both places or in none.
		  (not (same-place np1 np2 nil))
		  ;; A pronoun after a noun is wanted: Ruth opened the letter and she closed the door.
		  (or (subsume 'pronoun (below np1 'cat))
		      (not (subsume 'pronoun (below np2 'cat)))))
	     ;; There is a cat in the garden and a dog in the house.
	     (and (subsume 'existential (below clause1 'process-type))
		  (subsume 'existential (below clause2 'process-type))
		  (same-verb clause1 clause2)))
	 ;; The auxiliary of a question goes too: Did Ruth open the letter and close the door?
	 ;; It must be the same.  Not: Did Ruth open the letter and will Ruth close the door?
	 (or (not (eq (below clause2 'mood) 'yes-no))
	     (and (every #'(lambda (feature)
			     (equal (below clause1 'fronted-aux feature)
				    (below clause2 'fronted-aux feature)))
			 '(tense person number))
		  (equal (front-verb clause1) (front-verb clause2))
		  ;; Does Ruth have to open the letter and does she close the door?   Not: and close the door
		  (or (null (nth-value 1 (front-verb clause1)))
		      (nth-value 1 (front-verb clause2)))
		  (not (eq (below clause1 'process 'polarity) 'negative))
		  (not (eq (below clause2 'process 'polarity) 'negative)))))))


;; TYPE DECLARATIONS
;; =================

;; CATEGORY HIERARCHY
;; ------------------
;;
;; 1. SEMANTIC (non-lexical) vs. LEXICAL-CAT
;; Input to grammar can be either lexicalized or non-lexicalized.
;; When it is lexicalized, cat are CLAUSE, VERB-GROUP, NP, PP, AP, NOUN,
;; ADJ.
;; When it is non-lexicalized, it needs to be lexicalized first (each
;; constituent) before the grammar for syntax can work.  In this case,
;; input contains semantic cats EVENT or THING with a concept
;; specification.  The concept is then lexicalized and the cat is
;; specialized to one of the lexical cats. So hierarchy is top for semantic
;; cats and below lexical cats.
;;
;; 2. SIMPLE - COMPLEX RELATIONS
;; Treat complex constructions to be the same cat as their constituents
;; For example, a conjunction of NPs is an NP.
;; To handle complex constructions, the feature complex is added to a
;; constituent.
;; (complex none) -> simple constituent
;; (complex conjunction)
;; (complex apposition)
;; (complex list)
;; [Distinctions are explained below]
;; Whenever the grammar puts restrictions on the filler of a syntactic
;; function (like subject must be an NP), we mean either simple or complex.
;; But grammatical description of complex is different.  So use types to
;; allow for a simple reference to either simple or complex:

(defun reset-surge-types ()
  (reset-typed-features)

(define-feature-type semantic-cat (lexical-cat event relation set thing))

(define-feature-type thing (zero-article-thing article-thing
					       countable mass))
(define-feature-type set (collective-set distributive-set))
(define-feature-type zero-article-thing (season institution meal illness
						transportation))

;; reference-type: each letter, every letter
(define-feature-type non-specific (distributive collective))

(define-feature-type number (singular plural))
(define-feature-type plural (dual not-one))

(define-feature-type lexical-cat (clause verb-group np ap pp np-head adj prep
					 conj phrase address utterance))

(define-feature-type clause (simple-clause complex-clause))
(define-feature-type verb-group (simple-verb-group complex-verb-group))
(define-feature-type np (simple-np complex-np))
(define-feature-type pp (simple-pp complex-pp))
(define-feature-type ap (simple-ap complex-ap))
(define-feature-type np-head (simple-np-head complex-np-head))
(define-feature-type cardinal (simple-cardinal complex-cardinal))
(define-feature-type ordinal (simple-ordinal complex-ordinal))

;; The cats that can serve as np heads
;; JR: added person-name and team-name
(define-feature-type simple-np-head
  (noun noun-compound measure partitive name))
;; Name is quite domain specific: add your types of names here...
(define-feature-type name (person-name team-name))
(define-feature-type noun (simple-noun complex-noun))
(define-feature-type adj  (simple-adj complex-adj))

;; A single complex construct handles all the similarities between complex
;; constructs and handles the recursion.
(define-feature-type complex (clause verb-group np ap pp np-head adj adv
				     cardinal ordinal))

;; The NP hierarchy
(define-feature-type simple-np
  (pronoun common proper measure partitive date address absolute-time))
;; JR-added 3/7/95: address to simple-np types

(define-feature-type proper (trivial-proper basic-proper compound-proper))
(define-feature-type common (partitive))
(define-feature-type complex-np (pronoun common proper date partitive))
;; JR-added 3/2/95: partitive in complex-np types

(define-feature-type pronoun (personal-pronoun question-pronoun relative-pronoun
		              quantified-pronoun demonstrative-pronoun))

(define-feature-type det (possessive-det demonstrative-det article-det
					 question-det quantifier-det))
(define-feature-type question-det (question-possessive-det))
(define-feature-type possessive-det (question-possessive-det))

(define-feature-type adv (intensifier detensifier adv-p))

;; TRANSITIVITY SYSTEM:
;; Process-type       | Nuclear Semantic roles
;; -------------------+-------------------------------------------------
;; - simple           |
;; --- event          |
;; ----- material     | agent affected created range
;; -----              | [features:
;;                    |  effective: yes, no
;;                    |  agentive: yes, no
;;                    |  event-as: process, participant
;;                    |  effect-type: creative, dispositive]
;; ----- mental       | processor, phenomenon
;; ------- perceptual |
;; ------- cognitive  |
;; ------- emotional  |
;; ----- verbal       | sayer, addressee, verbalization
;; --- relation       | carrier, attribute
;; ---                | [features:
;;                    |  change-mode: maintain, change, neutral
;;                    |  mode: attributive, equative
;;                    |  relation-as: process, participant
;;                    | when mode attributive    | carrier, attribute
;;                    | when mode equative       | identified, identifier
;; ----- ascriptive   |
;; ----- locative     |  located, location
;; ------- spatial    |
;; ------- temporal   |
;; ------- accompaniment
;; ------- existential|
;; ----- possessive   |  possessor, possessed
;;                    |
;; - composite        | [features:
;;                    |  process:
;;                    |   event-struct
;;                    |   relation-struct]
;;                    | + the mappings are expressed in input.

;; Notes on treatment of relational processes:
;; relation-mode determines whether relation is symmetrical or not (can it
;; be passivized).
;; For relation processes, relation can be expressed in the verb or
;; in the participant (in which case it is a PP with the prep expressing
;; the relation).
;; relation-mode   | attributive, equative
;; circumstance-as | process, participant

;; Examples of composite processes [as per Fawcett-87]:
;; Complete listing in code before transitivity system of composite processes.
;; I went home           = Carrier+Agent Proc Loc
;; I sent Ivy to Peru    = Ag Pro Carrier+Affected Loc
;; The package went to Pery = Affected+Carrier Proc Location
;; Ivy received the keys = Possessor+Affected Proc Possessed
;; Ivy took the key      = Agent+Possessor Proc Possessed [change]
;; Ivy kept the key      = Agent+Possessor Proc Possessed [maintain]
;; I gave Ivy the key    = Agent Proc Affected+Possessor Possessed
;; I cooked Lopez diner  = Agent Proc Possessor Created+Possessed
;; The kettle boiled dry = Affected+Carrier Proc Attribute
;; They elected Ivy the boss = Agent Proc Affected+Identified Identifier
;; He painted the shed green = Agent Proc Affected+Carrier Attribute
;; Ike drove Ivy to Peru = Ag Proc Aff+Ca Loc

(define-feature-type process-class (lexical simple-process composite))
(define-feature-type simple-process (event relation))
(define-feature-type event (material mental verbal))
(define-feature-type mental   (perception thinking))
(define-feature-type relation (ascriptive possessive locative))
(define-feature-type locative (spatial temporal accompaniment
				       existential natural-phenom))

;; Composite functions: only the possible combinations are defined here
(define-feature-type participant
  (agent affected created carrier identified))
(define-feature-type agent (agent-carrier third-party-agent agent-identified))
(define-feature-type affected (affected-carrier affected-identified))
(define-feature-type created (created-carrier))
(define-feature-type carrier (located possessor))
(define-feature-type located (agent-carrier affected-carrier created-carrier))
(define-feature-type possessor
  (agent-carrier affected-carrier created-carrier))
(define-feature-type identified (agent-identified affected-identified))


;; JR-added-1/19/93
;; Core Syntactic Roles
(define-feature-type synt-role (subject obj complement))
(define-feature-type obj (object iobject dative by-obj))
(define-feature-type complement (subj-comp obj-comp))

;; Case: subjective or one of the cases an object can have
;; Peter hurt himself.  He lost his key and found hers.
(define-feature-type object-case (objective possessive reflexive))
;; The possessive of a pronoun before what it determines
;; It is hers.  Her opening the letter surprised me.
(define-feature-type possessive (possessive-determiner))

;; JR-added-1/19/93
;; Adverbial Syntactic Roles
(define-feature-type synt-adverbial (adjunct disjunct))
(define-feature-type adjunct (pred-adjunct sent-adjunct))

;; JR-added-1/19/93
;; Adverbial Semantic Roles
(define-feature-type sem-adverbial (pred-modif circum))
(define-feature-type pred-modif
  (location direction origin destination path distance duration manner means
   instrument comparison score))
(define-feature-type circum
  (location distance origin time duration frequency co-event reason
            result purpose behalf condition concessive-condition concession
            contrast exception inclusion substitution addition accompaniment
            opposition manner means comparison matter standard perspective))
(define-feature-type sem-adverbial (spatial temporal causal conditional
				    determinative how topical))
(define-feature-type spatial
    (location direction origin destination path distance))
(define-feature-type temporal (time duration frequency co-event))
(define-feature-type causal (reason result purpose behalf co-event))
(define-feature-type conditional (condition concessive-condition concession))
(define-feature-type determinative (contrast opposition exception inclusion
				    substitution addition accompaniment))
(define-feature-type how (manner means instrument comparison))
(define-feature-type topical (matter standard perspective))


;; OPTIONAL CIRCUMSTANCIAL ROLES:
;; The default preposition can be overriden by specifying the corresponding
;; feature in the verb (cf. info needed in verb) or adding a feature prep
;; in the role.  The feature in the role has priority if it is given.
;; -------------------------------------------------------------------
;; Role name        | Default preposition  | Default relative pronoun
;; -----------------+----------------------+--------------------------
;; to-loc           | to                   | where
;; from-loc         | from                 | where
;; at-loc           | at                   | where
;; in-loc           | in                   | where
;; on-loc           | on                   | where
;; instrument       | with                 | with (embedded)
;; purpose          | in order to + clause |
;;                  | for + np             | for (embedded)
;; at-time          | at                   | when
;; accompaniment    | with                 | with (embedded)


;; time-relater (must be an adverb, appears first in clause)
;; cond-relater (must be an adverb, appears just after time - if or then)


;; INFORMATION NEEDED IN VERB:
;;      Feature     |               Possible values
;; -----------------+------------------------------------------------
;; process-class    :    any process-type
;; process-structure:    like in process described in transitivity above
;; dative-prep      : 	 "to", "for"
;; to-loc-prep      :    "to", ... any preposition
;; from-loc-prep    :    "from",...
;; on-loc-prep      :    "on",...
;; instrument-prep  :    "with", "using" ...
;; purpose-prep     :    "for"
;; accompaniment-prep:   "with",...
;; subject-clause   :    infinitive, present-participle, that, none
;; object-clause    :    infinitive, present-participle, that, none
;;                  :    (without them the mood is that of the clause, or
;;                  :    follows from its subject: open-mood in clause.lisp)
;; particle         :    "off" ... (for "to take off" when particle is
;;                  :    mobile, when it is not mobile, lex should be
;;                  :    "give up" (in one string).
;; preposition      :    cf Quirk 12 (not implemented yet)


;; MOOD SYSTEM:
;; ------------------------------------------------------------------
;; Changed by JR 1-16-92: removed unimplemented stuff
;;                        added verbless, bound-adverbial
;;                        subdivided infinitive

(define-feature-type mood (finite non-finite))
(define-feature-type finite (declarative interrogative bound relative))
(define-feature-type non-finite (imperative participle infinitive verbless))
(define-feature-type participle (past-participle present-participle))
(define-feature-type infinitive
    (to-infinitive for-to-infinitive bare-infinitive))
(define-feature-type to-infinitive (wh-infinitive))
(define-feature-type interrogative (yes-no wh))
(define-feature-type wh (wh-full wh-possessive wh-partial))
(define-feature-type bound (bound-nominal bound-adverbial))
(define-feature-type bound-nominal
    (bound-nominal-declarative bound-nominal-subjunctive wh-nominal))
(define-feature-type wh-nominal (wh-ever-nominal))
(define-feature-type relative
    (simple-relative embedded-relative possessive-relative))



;; MODALITY
;; ------------------------------------------------------------------
;; EPISTEMIC-MODALITY: fact/inference/possible/"should"... (the modal)
;; DEONTIC-MODALITY: duty/authorization/(the modal - string)
(define-feature-type modality (epistemic-modality deontic-modality))
(define-feature-type epistemic-modality (fact inference possible))
(define-feature-type deontic-modality (duty authorization))


;; SCOPE: role (value is the name of the role under scope in the relative
;;        clause)


;; SEMANTIC INFORMATION NEEDED IN NPs:
;; ------------------------------------------------------------------
;; SYNTAX:
;; animate:           	 yes/no
;; number:            	 plural/singular
;; definite:          	 yes/no
;; person:            	 first/second/third
;; gender:            	 masculine/feminine/neuter
;; case:              	 subjective/objective/possessive/reflexive
;;                       possessive-determiner: a possessive before what it
;;                       determines (her, not hers)
;; distance:          	 far/near
;; countable:         	 yes/no
;; collective:        	 yes/no

;; CONSTITUENTS OF NPs   relevant features
;; ------------------------------------------------------------------
;; determiner:           definite/distance/demonstrative/possessive
;; describer:
;; head:                 (syntax) lex/animate/person/number/gender/case
;; classifier:
;; qualifier:            restrictive [yes/no]
;; possessor:            an NP
;; cardinal:             an fd with ((value n) (digit yes/no))
;; ordinal:              digit default is yes.
;;                       distinguishes bet. "1st" and "first".
;; (possessive determiners are described as NPs under possessor)


;; CONSTITUENTS OF APs   relevant features
;; ------------------------------------------------------------------
;; describer:            an adverb
;; head:                 an adj
;; qualifier:            restrictive [yes/no] in general a PP


;; NOTE ON CONJUNCTION AND APPOSITION:
;; Complex constructs used to be of (cat list) with (cat X) under common.
;; Now a complex is a (cat X) with a feature (complex T) where T can be:
;; conjunction:  the complex is a conjunction, specify the conjunction
;; apposition: apposition specify whether restrictive or not
;; list: flat list with no clear semantic explaining the juxtaposition of
;; the elements into a complex.


;; Define synonyms for tense names in such a way that tense name can be
;; used as an index in the alt
;; Cf Halliday-85 IFG pp180-181 for this list of 36 tenses of English.

(define-feature-type tense
  (present past future past-perfect present-perfect future-perfect
	   past-progressive present-progressive future-progressive
	   tense-10 tense-11 tense-12 tense-13 tense-14 tense-15
	   tense-16 tense-17 tense-18 tense-19 tense-20 tense-21
	   tense-22 tense-23 tense-24 tense-25 tense-26 tense-27
	   tense-28 tense-29 tense-30 tense-31 tense-32 tense-33
	   tense-34 tense-35 tense-36))

(define-feature-type present (simple-present tense-2))
(define-feature-type past (simple-past tense-1))
(define-feature-type future (simple-future tense-3))
(define-feature-type past-perfect (past-in-past tense-4))
(define-feature-type present-perfect (past-in-present tense-5))
(define-feature-type future-perfect (past-in-future tense-6))
(define-feature-type past-progressive (present-in-past tense-7))
(define-feature-type present-progressive (present-in-present tense-8))
(define-feature-type future-progressive (present-in-future tense-9))
(define-feature-type tense-10 (future-in-past past-future))
(define-feature-type tense-11 (future-in-present))
(define-feature-type tense-12 (future-in-future))
(define-feature-type tense-13 (past-in-future-in-past past-future-perfect))
(define-feature-type tense-14 (past-in-future-in-present))
(define-feature-type tense-15 (past-in-future-in-future))
(define-feature-type tense-16 (present-in-past-in-past
			       past-perfect-progressive))
(define-feature-type tense-17 (present-in-past-in-present
			       present-perfect-progressive))
(define-feature-type tense-18 (present-in-past-in-future
			       future-perfect-progressive))
(define-feature-type tense-19 (present-in-future-in-past
			       past-future-progressive))
(define-feature-type tense-20 (present-in-future-in-present
			       present-future-progressive))
(define-feature-type tense-21 (present-in-future-in-future
			       future-future-progressive))
(define-feature-type tense-22 (future-in-past-in-past))
(define-feature-type tense-23 (future-in-past-in-present))
(define-feature-type tense-24 (future-in-past-in-future))
(define-feature-type tense-25 (past-in-future-in-past-in-past))
(define-feature-type tense-26 (past-in-future-in-past-in-present))
(define-feature-type tense-27 (past-in-future-in-past-in-future))
(define-feature-type tense-28 (present-in-past-in-future-in-past
			       past-future-perfect-progressive))
(define-feature-type tense-29 (present-in-past-in-future-in-present
			       present-future-perfect-progressive))
(define-feature-type tense-30 (present-in-past-in-future-in-future))
(define-feature-type tense-31 (present-in-future-in-past-in-past))
(define-feature-type tense-32 (present-in-future-in-past-in-present))
(define-feature-type tense-33 (present-in-future-in-past-in-future))
(define-feature-type tense-34 (present-in-past-in-future-in-past-in-past))
(define-feature-type tense-35 (present-in-past-in-future-in-past-in-present))
(define-feature-type tense-36 (present-in-past-in-future-in-past-in-future))

) ;; reset-surge-types

(reset-surge-types)


;; ============================================================
(provide "types")
;; ============================================================
