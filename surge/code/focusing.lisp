;;; -*- Mode:Lisp; Syntax:Common-Lisp; Package: -*-
;;; -----------------------------------------------------------------------
;;; File:         focusing.lisp
;;; Description:  Focusing adverbs: only, just, even, also, too, alone
;;; Author:       Michael Elhadad
;;; Created:      29 Dec 2026  SURGE 2.4 VERSION
;;; Modified:     30 Dec 2026: The subject of a passive with a preposition (said-part)
;;;                            The raising verb: Ruth only seems to sleep
;;;                            focusing-adverb without a category
;;; -----------------------------------------------------------------------
;;; FUF - a functional unification-based text generation system. (Ver. 5.4)
;;;
;;; Copyright (c) 1987-2027 by Michael Elhadad.
;;;
;;; Released under the MIT License. See the file LICENSE.
;;; -----------------------------------------------------------------------

;; ============================================================
;; FOCUSING ADVERBS
;; ============================================================
;; A clause can have three, in focusing-1, focusing-2 and focusing-3.  The numbers are their scope, widest first.
;; Each says what it focuses on, next to it or not; the grammar chooses the place:
;;
;; ((cat clause) (tense past) (proc ((type material) (lex "open")))
;;  (partic ((agent ((cat proper) (lex "Ruth"))) (affected ((cat common) (lex "letter")))))
;;  (focusing-1 ((lex "only") (on {^2 partic affected}))))              Ruth only opened the letter.
;;
;; lex            : the adverb
;; on             : path to a constituent that is said, in this clause or in one below it.  {^2 proc} is the verb
;;                  with all that follows it.
;; place          : medial    Ruth only opened the letter.
;;                  adjacent  Ruth opened only the letter.   The manager alone slept.
;;                  final     Ruth opened the letter too.
;; under-negation : yes       Ruth didn't just open the letter.
;;                  no        Ruth just didn't open the letter.
;; punctuation    : It gets noisy here, especially on weekends.   (punctuation ((before ",")))
;;
;; Without place:              focus in the subject    focus elsewhere
;;   only, just, all others    adjacent                medial
;;   even                      adjacent                medial (after not, though it is never under-negation)
;;   also, likewise            medial                  medial
;;   too, as well              final                   final   (either, if the clause is negative)
;;   alone, for instance       adjacent, after it      adjacent, after it
;;   especially                adjacent                medial, but adjacent to a role of circum
;;
;; If the usual place cannot be used, the adverb goes next to its focus.  An input that cannot be said as it is
;; given fails: nothing is left out, and nothing is merged (see focusing-places).
;;
;; In the constituents: focusing-adverb   before all the rest: only Ruth, only on Monday, only because she slept
;;                      focusing-after    after all the rest: the manager alone
;;                      They are in the patterns.  No alt says none: it would double the search in every phrase.
;; In the verb group:   focusing-over-not     Ruth just didn't open the letter.
;;                      focusing-over-adverb  Ruth has just never opened the letter.
;;                      focusing-adverb       Ruth didn't just open the letter.  Ruth has never even opened it.
;; At the end:          focusing-before-adverbials, focusing-final
;; In front:            focusing-in-front     So did Peter.  Neither did Peter.  (with inversion: inversion.lisp)

(in-package "FUG5")

;; ------------------------------------------------------------
;; The adverbs
;; ------------------------------------------------------------

(defun focusing-type (word)
  "How is this focusing adverb placed?"
  (flet ((in (&rest words) (member word words :test #'string-equal)))
    (cond ((in "even") 'scalar)
	  ((in "also" "likewise" "similarly") 'additive)
	  ((in "too" "as well" "either" "above all" "most of all") 'final)
	  ((in "alone" "in particular" "for example" "for instance") 'after)
	  ((in "especially") 'particular)
	  ((in "so" "neither" "nor") 'so)	; So did Peter: see inversion.lisp
	  (t 'restrictive))))

(defun same-focusing-word (word1 word2)
  "Too and either are one word, and so are so and neither: *So did Peter too."
  (flet ((word (word) (if (member word '("either" "so" "neither" "nor") :test #'string-equal) "too" word)))
    (and (stringp word1) (stringp word2) (string-equal (word word1) (word word2)))))

(defun words-in (place)
  "The words of an adverb at this absolute path, or of all the adverbs in a list or conjunction"
  (let ((lex (below place 'lex)))
    (append (and (stringp lex) (list lex))
	    (mapcan #'(lambda (list)
			(do ((list (path-extend place list) (path-extend list 'cdr))
			     (words nil (append words (words-in (path-extend list 'car)))))
			    ((not (consp (below list 'car))) words)))
		    (list 'elements 'distinct)))))

;; ------------------------------------------------------------
;; The focus
;; ------------------------------------------------------------

(defun inside (constituent phrase)
  "Is constituent the phrase or a part of it?  Both are absolute paths, as given by leads-to."
  (path-prefix constituent phrase))

(defun place-below (place &rest features)
  "The absolute path to which features lead from place"
  (leads-to (path-append place (make-path :l features)) nil))

(defun is-said (constituent)
  "Is the constituent at this absolute path said where it stands?  Not if it is displaced by a question or a relative
   clause, if it is the subject of an infinitive, or if it is left out with (verb-phrase-ellipsis yes):
   What did Ruth open?   The letter that Ruth opened   Ruth wants to open the letter."
  (let ((arcs (path-l constituent)))
    (loop for n from 0 to (length arcs)
	  for place = (make-path :l (subseq arcs 0 n))
	  never (or (eq (below place 'gap) 'yes)
		    (some #'(lambda (feature)
			      (let ((displaced (place-below place feature)))
				(and (not (path-equal displaced (path-extend place feature)))
				     (inside constituent displaced))))
			  '(scope controlled))
		    (and (eq (below place 'verb-phrase-ellipsis) 'yes)
			 (not (in-topic constituent place))	; This letter, Ruth didn't.
			 (not (in-subject constituent place))	; This bed was, for: slept in.
			 (some #'(lambda (part) (inside constituent (apply #'place-below place part)))
			       '((process) (pred-modif) (particle) (preposition-after-verb) (internal-adverb) (post-adverb)
				 (synt-roles object) (synt-roles iobject) (synt-roles subj-comp)
				 (synt-roles obj-comp) (synt-roles dative) (synt-roles by-obj))))))))

(defun left-out-agent (constituent clause)
  "Is it in the agent of a passive clause that does not say its agent?"
  (and (eq (below clause 'agentless) 'yes)
       (inside constituent (place-below clause 'oblique 1))
       (notany #'(lambda (role) (inside constituent (place-below clause 'synt-roles role)))
	       '(subject subj-comp))))

(defun in-subject (constituent clause)
  (inside constituent (place-below clause 'synt-roles 'subject)))

(defun in-verb (constituent clause)
  (or (inside constituent (place-below clause 'process))
      (and (below clause 'raising) (inside constituent (place-below clause 'raising)))))	; Ruth only seems to sleep.

(defun before-the-verb (constituent clause)
  "Is it in an adverbial in front of the clause, or in words before their speaker?   ``I know,'' said Ruth."
  (or (some #'(lambda (place)
		(inside constituent (leads-to (path-append clause (path-cdr place)) nil)))
	    (places 'header 'front))
      (and (eq (below clause 'synt-roles 'object 'fronted) 'yes)
	   (inside constituent (place-below clause 'synt-roles 'object)))))

(defun phrase-of (constituent)
  "The absolute path of the phrase next to which an adverb can focus on this constituent, or nil:
   the letter for its describer or its number, on Monday for Monday, to open the letter for open"
  (labels ((up (place) (path-butlast place))
	   (name (place) (car (path-last place)))
	   (phrase (place)
	     (or (member (name place) '(possessor qualifier comparison))
		 (member (name (up place))
			 '(participants partic lexical-roles lex-roles oblique synt-roles
			   circumstances circum predicate-modifiers pred-modif))
		 (and (eq (name place) 'car) (phrase (whole place)))))
	   ;; the conjunction in which this is a conjunct
	   (whole (place)
	     (do ((list (up place) (up list)))
		 ((not (eq (name list) 'cdr))
		  (if (eq (name list) 'distinct) (up list) '{})))))
    (cond ((path-null constituent) nil)
	  ;; the subject: Even this letter was looked at.
	  ((preposition-only constituent) (place-below constituent 'np))
	  ((preposition-only (up constituent)) constituent)
	  ((and (eq (name constituent) 'np) (consp (below (up constituent) 'prep)))
	   (up constituent))
	  ((phrase constituent) constituent)
	  (t (phrase-of (up constituent))))))

(defun prepositional-phrase-of (constituent clause)
  "The phrase in which the clause says a participant or an old role of circum with a preposition: by Ruth, to Ruth,
   in the garden for in-loc"
  (find-if #'(lambda (phrase)
	       (and (path-equal constituent (place-below phrase 'np)) (not (preposition-only phrase))))
	   (append (mapcar #'(lambda (role) (place-below clause 'synt-roles role))
			   '(by-obj dative obj-comp subj-comp iobject object))
		   (mapcar #'(lambda (role) (place-below clause 'circumstances role))
			   '(location location2 origin destination))
		   (mapcar #'(lambda (role) (place-below clause 'predicate-modifiers role))
			   '(location origin destination)))))

(defun focusing-phrase (focus clause)
  "Like phrase-of, but nil if the phrase is not below this clause, or has no place for the adverb"
  (let* ((phrase (phrase-of focus))
	 (phrase (and phrase (or (prepositional-phrase-of phrase clause) phrase)))
	 (cat (and phrase (below phrase 'cat))))
    (and phrase
	 (inside phrase clause)
	 (not (path-equal phrase clause))
	 (or (null cat)
	     (and (some #'(lambda (type) (subsume type cat)) '(np pp ap adv clause))
		  (notany #'(lambda (type) (subsume type cat)) '(date address absolute-time))))
	 phrase)))

(defun in-focus (role path)
  "Is a focusing adverb of this clause on this role, or on a part of it?   (control (in-focus '{^ circum time} path))"
  (some #'(lambda (name)
	    (let ((on (leads-to (path-append '{^} (make-path :l (list name 'on))) path)))
	      (and (gdp *input* on) (inside on (leads-to role path)))))
	'(focusing-1 focusing-2 focusing-3)))

;; ------------------------------------------------------------
;; The places
;; ------------------------------------------------------------

(defun negation-of (clause)
  "What makes this clause negative?
   not      Ruth didn't open the letter.
   fronted  Didn't Ruth open the letter?
   never    Ruth has never opened the letter.   (the name of its slot)"
  (flet ((negative (&rest features) (subsume 'negative (apply #'below clause features))))
    (if (or (negative 'polarity) (negative 'process 'polarity))
	(if (or (and (subsume 'interrogative (below clause 'mood)) (not (is-cleft clause)))
		(member (clause-inversion clause) '(auxiliary so)))	; Only this letter did Ruth not open.
	    'fronted
	  'not)
      (find-if #'(lambda (slot) (member "never" (words-in (place-below clause slot)) :test #'string-equal))
	       '(adverb pre-adverb internal-adverb)))))

(defun under-negation (type given negation subject place)
  "yes, no, or nil if what is given cannot be.  place is the one that is given, or nil."
  (cond ((or (null negation) subject (eq type 'scalar)) ; even has scope over not
	 (if (eq given 'yes) nil 'no))
	(given given)
	((eq negation 'fronted) 'yes)	; Didn't Ruth also open the letter?
	((and (eq type 'additive) (eq place 'adjacent)) 'yes)	; Ruth didn't open also the letter.
	((member type '(additive final)) 'no)
	(t 'yes)))

(defun medial-place (type under negation clause)
  "The slot of the verb group for the adverb, or nil"
  (let ((before (and (eq under 'no) (not (eq type 'scalar)))))
    (cond ((or (eq (below clause 'mood) 'verbless) (eq (below clause 'process 'gap) 'yes)) nil)
	  ((null negation) 'focusing-adverb)
	  (t (ecase negation
	       (not (if before 'focusing-over-not 'focusing-adverb))
	       (fronted (if before nil 'focusing-adverb))
	       (adverb (if before 'focusing-over-adverb 'focusing-adverb))
	       (pre-adverb (if before nil 'focusing-adverb))
	       (internal-adverb (if before 'focusing-adverb nil)))))))

(defun final-place (clause)
  "Before the adverbials at the end if one is a clause: Ruth slept too, because she was tired."
  (if (some #'(lambda (place)
		(subsume 'clause (below (path-append clause (path-cdr place)) 'cat)))
	    (places 'end))
      'focusing-before-adverbials
    'focusing-final))

(defun adverbs-around (clause focus phrase)
  "All the words in the slots for adverbs of the clause, of the focus and of its phrase"
  (append
   (mapcan #'(lambda (place) (words-in (leads-to (path-append clause (path-cdr place)) nil)))
	   (places 'front 'middle 'end 'final))
   (words-in (place-below clause 'circumstances 'addition))
   (mapcan #'(lambda (place)
	       (and place
		    (mapcan #'(lambda (features) (words-in (apply #'place-below place features)))
			    '((adverb) (determiner adverb) (prep adverb) (np adverb) (modifier)))))
	   (list focus phrase))))

(defun focusing-place (name clause others)
  "The slot of one focusing adverb and all that led to it, or nil if it cannot be said.  others are those before it."
  (let* ((adverb (path-extend clause name))
	 (word (below adverb 'lex))
	 (type (and (stringp word) (focusing-type word)))
	 (focus (said-part (place-below adverb 'on)))
	 (given (below adverb 'place)))
    (if (and type
	     (every #'(lambda (pair)
			(member (car pair) '(lex on place under-negation punctuation adverb phrase)))
		    (gdp *input* adverb))
	     (member given '(nil medial adjacent final))
	     (member (below adverb 'under-negation) '(nil yes no))
	     (gdp *input* focus)
	     (not (eq (gdp *input* focus) 'none))
	     (inside focus clause)
	     (not (path-equal focus clause))
	     (not (inside focus adverb))
	     (is-said focus)
	     (not (left-out-agent focus clause))
	     ;; *The letter, Peter knows that Ruth only opened, with only on the letter
	     (notany #'(lambda (above) (in-topic focus above))
		     (clauses-around clause '{})))
	(let* ((subject (in-subject focus clause))
	       (verb (in-verb focus clause))
	       (cleft (and (is-cleft clause) (inside focus (place-below clause 'cleft 'on))))
	       (topic (in-topic focus clause))
	       (front (or topic (before-the-verb focus clause)))
	       (negation (negation-of clause))
	       ;; Especially this letter, Ruth didn't open: the topic is not under not
	       (under (under-negation type (below adverb 'under-negation) negation
				      (or subject (and topic (not (member type '(additive final))))
					  (and front (string-equal word "only")))
				      given))
	       (phrase (and (not verb) (focusing-phrase focus clause)))
	       (again (find word others :key #'(lambda (other) (getf other 'word)) :test #'same-focusing-word)))
	  (labels ((used (place) (find place others :key #'(lambda (other) (getf other 'place))))
		   (medial ()
		     (and (not (member type '(final after)))
			  (not cleft)
			  (or (eq type 'additive) (not (or subject front)))
			  (not (and again (member (getf again 'place)
						  '(focusing-over-not focusing-over-adverb focusing-adverb))))
			  (medial-place type under negation clause)))
		   (final ()
		     (and (or (member type '(final additive)) (string-equal word "only"))
			  (not cleft)
			  (not (used 'focusing-final))
			  (not (used 'focusing-before-adverbials))
			  (final-place clause)))
		   (adjacent ()
		     (cond (verb (medial))
			   ((null phrase) nil)
			   ;; Only one adverb is next to a phrase, also of those in the clauses above this one
			   ((some #'(lambda (slot)
				      (let ((other (place-below phrase slot)))
					(and (gdp *input* other)
					     (not (eq (gdp *input* other) 'none))
					     (not (path-equal other (place-below adverb 'adverb))))))
				  '(focusing-adverb focusing-after))
			    nil)
			   ((find phrase others :test #'(lambda (phrase other)
							  (and (member (getf other 'place)
								       '(focusing-adverb-of-phrase focusing-after))
							       (path-equal phrase (getf other 'phrase)))))
			    nil)
			   ((member type '(final after))
			    (and (not (subsume 'clause (below phrase 'cat)))
				 (not (subsume 'ap (below phrase 'cat)))
				 (not (subsume 'adv (below phrase 'cat)))
				 (not (eq (car (path-last phrase)) 'possessor))
				 'focusing-after))
			   ;; Ruth didn't open just the letter: just is under not there
			   ((and negation (eq under 'no) (not (eq type 'scalar)) (not (or subject front))) nil)
			   ;; Only on Monday did Ruth sleep.   *Just on Monday, Ruth slept.   Even on Monday, Ruth slept.
			   ((and front
				 (eq type 'restrictive)
				 (not (and (string-equal word "only")
					   (member (clause-inversion clause) '(auxiliary place)))))
			    nil)
			   (t 'focusing-adverb-of-phrase))))
	    (let ((place (case (if (eq type 'so) 'so given)
			   (so (and (null given) (null again) (eq (clause-inversion clause) 'so) 'focusing-in-front))
			   (medial (medial))
			   (adjacent (adjacent))
			   (final (final))
			   (t (or (case type
				    (final (final))
				    (after (adjacent))
				    (additive (medial))
				    (t (if (or subject again
					       (and (eq type 'particular)
						    (inside focus (place-below clause 'circumstances))))
					   (adjacent)
					 (medial))))
				  (adjacent)
				  (medial))))))
	      (and place
		   under
		   (not (and again (eq type 'final))) ; *too too
		   ;; Ruth just didn't even open the letter, but nothing under not has scope over the one before it
		   (not (and negation (eq under 'no) (find 'yes others :key #'(lambda (other) (getf other 'under)))))
		   (notany #'(lambda (other) (same-focusing-word word other)) (adverbs-around clause focus phrase))
		   (not (and again (path-equal focus (getf again 'focus))))
		   (list 'name name 'place place 'word word 'focus focus 'phrase phrase 'under under
			 'negative (and negation t)))))))))

(defun focusing-places (path)
  "What focusing-place returns for all the focusing adverbs of a clause, or nil if one of them cannot be said.
   (control (focusing-places path))"
  (let ((clause (leads-to '{^} path))
	(places nil))
    (dolist (name '(focusing-1 focusing-2 focusing-3) (nreverse places))
      (when (below clause name)
	(let ((place (focusing-place name clause (reverse places))))
	  (if place (push place places) (return nil)))))))

(defun focusing-in (name path)
  "The slot of this focusing adverb   (control (eq (focusing-in 'focusing-1 path) 'focusing-final))"
  (getf (find name (focusing-places path) :key #'(lambda (place) (getf place 'name))) 'place))

(defun has-focusing (path)
  "Has the clause focusing adverbs?   (control (has-focusing path))"
  (some #'(lambda (name) (below (leads-to '{^} path) name)) '(focusing-1 focusing-2 focusing-3 focusing-4)))

(defun phrase-in-focus (path)
  "For (focusing-1 ((phrase #(external phrase-in-focus))))"
  (let* ((name (car (path-last (path-butlast path))))
	 (clause (path-butlast path 2))
	 (place (find name (focusing-places (path-extend clause 'control)) :key #'(lambda (place) (getf place 'name)))))
    (getf place 'phrase)))

(defun becomes-either (name path)
  "Ruth didn't open the letter either.   (control (becomes-either 'focusing-1 path))"
  (let ((place (find name (focusing-places path) :key #'(lambda (place) (getf place 'name)))))
    (and (member (getf place 'word) '("too" "as well") :test #'string-equal)
	 (getf place 'negative)
	 (member (getf place 'place) '(focusing-final focusing-before-adverbials))
	 (eq (getf place 'under) 'no))))

(defun becomes-neither (name path)
  "Neither did Peter, for so in a negative clause.   (control (becomes-neither 'focusing-1 path))"
  (let ((place (find name (focusing-places path) :key #'(lambda (place) (getf place 'name)))))
    (and (string-equal (or (getf place 'word) "") "so")
	 (getf place 'negative))))

;; ------------------------------------------------------------
;; The grammar
;; ------------------------------------------------------------

;; One adverb in its slot.  number is its number in the verb group, where all can be in one slot:
;; Ruth has also only opened the letter.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun focusing-branches (name number)
    (flet ((path (&rest arcs) (make-path :l arcs))
	   (in (slot) `(control (eq (focusing-in ',name path) ',slot))))
      `(((control (null (focusing-in ',name path)))
	 (,name none))
	((control (focusing-in ',name path))
	 (,name ((adverb ((cat adv)
			  (punctuation ,(path '^ '^ 'punctuation))))))
	 (alt focusing-word
	   (((control (becomes-either ',name path))
	     (,name ((adverb ((lex "either"))))))
	    ((control (becomes-neither ',name path))
	     (,name ((adverb ((lex "neither"))))))
	    ((control (not (or (becomes-either ',name path) (becomes-neither ',name path))))
	     (,name ((adverb ((lex ,(path '^ '^ 'lex)))))))))
	 (alt focusing-slot
	   (,@(mapcar #'(lambda (slot)
			  `(,(in slot) (process ((,slot ((,number ,(path '^ '^ '^ name 'adverb))))))))
		      '(focusing-adverb focusing-over-not focusing-over-adverb))
	    ,@(mapcar #'(lambda (slot)
			  `(,(in slot) (,slot ,(path '^ name 'adverb))))
		      '(focusing-final focusing-before-adverbials focusing-in-front))
	    ,@(mapcar #'(lambda (slot feature)
			  `(,(in slot)
			    (,name ((phrase #(external phrase-in-focus))
				    (adverb ,(path '^ 'phrase feature))))))
		      '(focusing-adverb-of-phrase focusing-after)
		      '(focusing-adverb focusing-after)))))))))

(defmacro def-focusing (alt name number)
  `(def-alt ,alt ,(focusing-branches name number)))

(def-focusing focusing-first focusing-1 1)
(def-focusing focusing-second focusing-2 2)
(def-focusing focusing-third focusing-3 3)

;; For a simple clause, when its subject and the places of its adverbials are known
(def-alt focusing
  (((control (not (has-focusing path)))
    (:& no-focusing)
    (process ((focusing-adverb none)
	      (focusing-over-not none)
	      (focusing-over-adverb none))))
   ((control (has-focusing path))
    (focusing-4 none)
    (cset ((- focusing-1 focusing-2 focusing-3)))
    (alt focusing-possible
      (((control (focusing-places path))
	(:! focusing-first)
	(:! focusing-second)
	(:! focusing-third)
	(focusing-final ((alt (given none))))
	(focusing-before-adverbials ((alt (given none))))
	(focusing-in-front ((alt (given none)))))
       ;; Fail without trying another voice, or another place for the adverbial: see define-bk-class in gr-modular.lisp
       ((control (not (focusing-places path)))
	(focusing-refused yes)
	(focusing-refused none)))))))

;; There is no input for an adverb that focuses in all the conjuncts.
(def-conj no-focusing
  (focusing-1 none)
  (focusing-2 none)
  (focusing-3 none)
  (focusing-4 none)
  (focusing-final none)
  (focusing-before-adverbials none)
  (focusing-in-front none))

;; An adverb before a clause: only to open the letter, only because she slept, only that Ruth slept
(def-alt focusing-before-clause (:index focusing-adverb)
  (((focusing-adverb none))
   ((focusing-adverb given)
    (focusing-adverb #(external adverb-by-default))
    (pattern (dots stop-header focusing-adverb dots start dots)))))

;; The adverbs of a slot in the verb group
(def-conj focusing-adverbs
  (cat focusing-adverbs)
  (1 ((alt (given none))))
  (2 ((alt (given none))))
  (3 ((alt (given none))))
  (cset ((= 1 2 3)))
  (pattern (1 2 3)))

(def-conj focusing-in-verb-group
  (alt focusing-adverb (:index focusing-adverb)
    (((focusing-adverb none))
     ((focusing-adverb given) (focusing-adverb ((cat focusing-adverbs))))))
  (alt focusing-over-not (:index focusing-over-not)
    (((focusing-over-not none))
     ((focusing-over-not given) (focusing-over-not ((cat focusing-adverbs))))))
  (alt focusing-over-adverb (:index focusing-over-adverb)
    (((focusing-over-adverb none))
     ((focusing-over-adverb given) (focusing-over-adverb ((cat focusing-adverbs)))))))


;; ============================================================
(provide "focusing")
;; ============================================================
