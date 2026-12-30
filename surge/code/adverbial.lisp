;;; -*- Mode:Lisp; Syntax:Common-Lisp; Package:  -*-
;;; -----------------------------------------------------------------------
;;; File:         adverbial.lisp
;;; Description:  New adverbial roles for SURGE:
;;;               predicate-modifiers mapped onto predicate-adjuncts,
;;;                circumstantials mapped onto sentence-adjuncts & disjuncts.
;;; Author:       Jacques Robin
;;; Created:      26 Nov 1992
;;; Modified:      5 Jul 1995: SURGE 2.2 VERSION
;;;               22 Apr 1996: Added matter to fset of predicate-modifiers
;;;               28 Dec 2026: SURGE 2.4 VERSION
;;;                            - for whom, with whom, against whom (not who)
;;;                            - Added location2 and, after SURGE 2.3 (Charles
;;;                              Callaway), time2
;;;                            - More categories after SURGE 2.3: np for time of
;;;                              relaters, np and clause for manner, pp for
;;;                              comparison and co-event, adv for addition, distance
;;;                              and result, list for location
;;;                            - By my car, by the noon train, by two cars
;;;                              (means-determiner)
;;;                            - No comma before a final co-event with a binder
;;;                            - With what, against which plan: whom only for
;;;                              animate (person-asked)
;;;                            - Relative clauses: by which, in which, for which;
;;;                              the house near which, but where for in, at, on;
;;;                              the nurse to whom (make-qrel)
;;;                            - In spite of what?  synt-funct of a disjunct is last
;;;                            - In questions and relative clauses adverbials
;;;                              without a position stay at the end:
;;;                              Where did Ruth sleep on Monday?
;;;                            - Added origin to circum
;;;               29 Dec 2026: - The input can put the roles of circum in a place:
;;;                              (end-adverbial-1 {^ circum time})
;;;                              (see THE PLACES OF ADVERBIALS)
;;;                            - The grammar uses only places that are free, and a
;;;                              constituent only one; relaters are placed first
;;;                            - A comma also after a disjunct that is not last
;;;                            - result like the other disjuncts (position front)
;;;                              instead of make-final-circum
;;;                            - A role in focus goes to the end (usual-place)
;;;                            - After a header: Saturday -- It was the letter that
;;;                              the nurse opened (the capital)
;;;               30 Dec 2026: This bed was slept in by Ruth: the phrase is not said
;;;                              in its place (passive.lisp)
;;;                            - relaters: position, the role comment (Ruth, of
;;;                              course, slept), a comma also before a relater
;;;                              in front: Peter knows that, however, Ruth slept.
;;;                            - (position middle) in a role of circum
;;;                              (parenthetical.lisp)
;;;                            - A capital after a header: Saturday -- The more ...
;;; -----------------------------------------------------------------------
;;; FUF - a functional unification-based text generation system. (Ver. 5.4)
;;;
;;; Copyright (c) 1987-2027 by Michael Elhadad.
;;;
;;; Released under the MIT License. See the file LICENSE.
;;; -----------------------------------------------------------------------

(in-package "FUG5")

;;=============================================================================
;; INVENTORY AND RELATIVE ORDERING OF ADVERBIAL ROLES
;;=============================================================================
;;
(def-alt old-circum
  (((circum none))
   ((circum given)
    (:! from-loc)
    (:! to-loc)
    (:! on-loc)
    (:! in-loc)
    (:! at-loc))))

;; If you add a predicate modifier to the grammar, add its name here too so
;; that the binding module will know how to look for it in the total fd.
;; Assumption: all pred-modifs appear under the feature (pred-modif ...)
;; within clauses.
(defun get-pred-modifiers ()
  '(score manner means instrument comparison matter direction distance
	  location path origin destination duration time))

(def-alt predicate-modifiers
  (((pred-modif none))
   ((pred-modif given)
    (pred-modif
     ((fset (score manner means instrument comparison matter direction
		   distance location path origin destination duration time))))

    ;; Watch out!
    ;; The order of the following alts is MEANINGFUL. It corresponds to
    ;; the default relative sentential ordering of the predicate adjuncts
    ;; realizing the corresponding semantic roles.
    (:! score)
    (:! manner-pred-modif)
    (:! means-pred-modif)
    (:! instrument-pred-modif)
    (:! comparison-pred-modif)
    (:! matter-pred-modif)
    (:! direction-pred-modif)
    (:! distance-pred-modif)
    (:! location-pred-modif)
    (:! path-pred-modif)
    (:! origin-pred-modif)
    (:! destination-pred-modif)
    (:! time-pred-modif)
    (:! duration-pred-modif))))

(def-alt circumstantials
  (((circum none))
   ((circum given)
    ;; Time2 (from SURGE 2.3) and location2 are for a second adverbial of the same role:
    ;; Ruth slept on Monday at noon.
    (circum ((fset (location location2 distance origin time time2 duration frequency
		    co-event reason result purpose behalf
                    condition concessive-condition concession contrast
		    exception inclusion substitution addition accompaniment
                    opposition manner means comparison matter standard
                    perspective to-loc from-loc at-loc on-loc in-loc))))

    ;; Watch out!
    ;; The order of the following alts is MEANINGFUL. It corresponds to
    ;; the default relative sentential ordering of the movable syntactic
    ;; constituents when they co-occur in the same position.
    (:! manner-circum)
    (:! accompaniment-circum)
    (:! opposition-circum)
    (:! matter-circum)
    (:! standard-circum)
    (:! perspective-circum)
    (:! behalf-circum)
    (:! distance-circum)
    (:! location-circum)
    (:! location2-circum)
    (:! origin-circum)
    ;; (:! result-circum)
    (:! duration-circum)
    (:! frequency-circum)
    (:! time-circum)
    (:! time2-circum)
    (:! means-circum)
    (:! reason-circum)
    (:! purpose-circum)
    (:! addition-circum)
    (:! comparison-circum)
    (:! concession-circum)
    (:! contrast-circum)
    (:! exception-circum)
    (:! substitution-circum)
    (:! condition-circum)
    (:! concessive-condition-circum)
    (:! inclusion-circum)
    (:! co-event-circum)
    (:! result-circum)

    ;; Add punctuation to the header and its immediately following constituent
    (:! header))))


;; Relaters are placed before the adverbials: However, on Monday, Ruth slept.
;; position is front, middle, after-auxiliary or end: see parenthetical.lisp for all but front.
(def-conj relaters
  (relaters ((fset (time cond comment))))
  (:! time-relater)
  (:! cond-relater))

(def-alt time-relater (:demo "Is there a time-relater?")
  ;; Time-relaters = fronted "first", "next", "then" etc.
  (((relaters ((time none))))
   ((relaters ((time given)))
    ;; However, Ruth slept.  This time, Ruth slept.  (np after SURGE 2.3)
    (relaters ((time ((cat ((alt (given adv))))
		      (synt-funct conjunct)))))
    (alt time-relater-position
      (((control (eq (relater-position 'time path) 'front))
	(alt time-relater-place
	  (((control (eq (free-place 'front path) 'front-adverbial-1))
	    (front-adverbial-1 {^ relaters time}))
	   ;; The input has something in the first place: On Monday, however, Ruth slept.
	   ((control (eq (free-place 'front path) 'front-adverbial-2))
	    (front-adverbial-2 {^ relaters time}))))
	(relaters ((time ((:! commas-in-front))))))
       ((control (eq (relater-position 'time path) 'end))
	(:! time-at-the-end))
       ;; Ruth, however, slept.   See parentheticals
       ((control (member (relater-position 'time path) '(middle after-auxiliary))))
       ((control (eq (relater-position 'time path) 'refused))
	(parenthetical-refused yes)
	(parenthetical-refused none)))))))

;; Peter knows that, however, Ruth slept.   But: Take the hammer and then, hit the nail.
;; (At the start of a sentence the linearizer drops the first comma.)
(def-alt commas-in-front
  (((control (equal #@{^ lex} "then"))
    (punctuation ((after ((alt (given ",")))))))
   ((control (not (equal #@{^ lex} "then")))
    (punctuation ((before ((alt (given ",")))) (after ((alt (given ",")))))))))

(def-alt cond-relater (:demo "Is there a cond-relater?")
  ;; Cond-relaters = fronted "then", "otherwise", "else" etc.
  ;; One alt for cond and comment: another one for a clause without them would lengthen the search
  (((relaters ((cond none) (comment none))))
   ((alt (((relaters ((cond given)))) ((relaters ((comment given))))))
    (:! cond-relater-position)
    (:! comment-relater))))

(def-alt cond-relater-position
  (((relaters ((cond none))))
   ((relaters ((cond given)))
    (relaters ((cond ((cat adv)
		      (synt-funct conjunct)))))
    (alt cond-position
      (((control (eq (relater-position 'cond path) 'front))
	(:! cond-relater-place))
       ((control (eq (relater-position 'cond path) 'end))
	(:! cond-at-the-end))
       ;; Ruth, then, slept.   See parentheticals
       ((control (member (relater-position 'cond path) '(middle after-auxiliary))))
       ((control (eq (relater-position 'cond path) 'refused))
	(parenthetical-refused yes)
	(parenthetical-refused none)))))))

(def-alt cond-relater-place
      (;; It is also the time-relater
       ((control (place-in-clause '{^ relaters cond} path)))
       ;; However, then Ruth slept.
       ((control (and (not (place-in-clause '{^ relaters cond} path))
		      (free '{^ front-adverbial-2} path)))
	(front-adverbial-2 {^ relaters cond}))
       ;; The input has something in the second place: Then, on Monday, Ruth slept.
       ((control (and (not (place-in-clause '{^ relaters cond} path))
		      (not (free '{^ front-adverbial-2} path))
		      (free '{^ front-adverbial-1} path)))
	(front-adverbial-1 {^ relaters cond}))))

;; What the speaker thinks of it: Ruth, of course, slept.   Ruth, I think, slept.   In the middle, if the input does not say
;; where.  A word, a phrase, or a clause whose object is not said: (partic ((processor ...) (phenomenon none)))
(def-alt comment-relater (:demo "Is there a comment?")
  (((relaters ((comment none))))
   ((relaters ((comment given)))
    (relaters ((comment ((cat ((alt (given adv))))
			 (synt-funct disjunct)))))
    (alt comment-position
      (((control (eq (relater-position 'comment path) 'front))
	(alt comment-place
	  (((control (eq (free-place 'front path) 'front-adverbial-1))
	    (front-adverbial-1 {^ relaters comment}))
	   ;; However, of course, Ruth slept.
	   ((control (eq (free-place 'front path) 'front-adverbial-2))
	    (front-adverbial-2 {^ relaters comment}))))
	(relaters ((comment ((:! commas-in-front))))))
       ((control (eq (relater-position 'comment path) 'end))
	(:! comment-at-the-end))
       ((control (member (relater-position 'comment path) '(middle after-auxiliary))))
       ((control (eq (relater-position 'comment path) 'refused))
	(parenthetical-refused yes)
	(parenthetical-refused none)))))))


;;=============================================================================
;; THE PLACES OF ADVERBIALS
;;=============================================================================
;;
;; In front:       front-adverbial-1, front-adverbial-2
;; In the middle:  pre-adverb, adverb, internal-adverb, post-adverb, mid-adverbial (see adverbs in clause.lisp)
;; At the end:     end-adverbial-1 ... end-adverbial-5, final-adverbial
;;
;; The input can put a role of circum in one of them with a path:
;;     (end-adverbial-1 {^ circum time}) (end-adverbial-2 {^ circum location})
;;     Ruth slept yesterday in the garden.
;; The grammar puts the other roles in the places that are free, in the order of predicate-modifiers and
;; circumstantials.  (position front) or (position end) in a role of circum asks for one side, not for a number.
;;
;; Only roles of circum can be put in a place, and no constituent is in two places: legal-places (see
;; simple-clause) refuses other inputs, and the grammar places a role only if place-in-clause does not find it.
;; An adverbial that is displaced takes no place (where the next one could be):
;;     Where did Ruth sleep on Monday?

;; The branches of an alt that puts a role in the place that finder returns:
;; (((control (eq (free-place 'end path) 'end-adverbial-1)) (end-adverbial-1 {^ circum time})) ...)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun place-branches (role finder kinds &rest features)
    (mapcar #'(lambda (place)
		(let ((name (car (path-last place))))
		  `((control (eq ,finder ',name)) (,name ,role) ,@features)))
	    (apply #'places kinds))))

(defmacro make-map-pred-modif (sem-role)
  (let* ((path (make-path :l (list '^ 'pred-modif sem-role)))
	 (place `(place-or-passive ',path path)))
    `(def-alt ,(read-from-string
		(concatenate 'string "map-" (string sem-role) "-pred-adjunct"))
       (((pred-modif ((,sem-role ((gap #(under yes)))))))
	((control ,place))
	((control (not ,place))
	 (alt end-place ,(place-branches path '(free-place 'end path) '(end))))))))


(defmacro make-pred-modif (sem-role)
  (let ((qrel-conj (read-from-string
		    (concatenate 'string (string sem-role) "-qrel")))
	(map-alt (read-from-string
		  (concatenate 'string
                               "map-" (string sem-role) "-pred-adjunct")))
	(cat-alt (read-from-string
		  (concatenate 'string
                               "cat-" (string sem-role) "-pred-adjunct"))))
    `(def-alt ,(read-from-string
		(concatenate 'string
                             (string sem-role) "-pred-modif"))
       (:demo ,(concatenate 'string
                            "Is there a " (string sem-role)
                            " predicate-modifier?"))
       (((pred-modif ((,sem-role none))))
	((pred-modif ((,sem-role given)
		      (,sem-role ((:& ,qrel-conj)
				  (:! ,cat-alt)
				  ;; Last: a question about it (displaced-constituent) waits for
				  ;; synt-funct, and needs the preposition.
				  (synt-funct #(external pred-adjunct-in-active))))))
         (cset ((+ ,(make-path :l (list '^ 'pred-modif sem-role)))))
	 (:! ,map-alt))))))


;; usual returns the place of the role if the input gives no place and no position (see types.lisp).
(defmacro make-map-circum (sem-role synt-funct
			   &optional (usual `(usual-place path ',(make-path :l (list '^ 'circum sem-role)))))
  (let* ((path (make-path :l (list '^ 'circum sem-role)))
	 (place `(place-or-passive ',path path)))
    (flet ((role (&rest features) `(circum ((,sem-role ,features)))))
      (let ((fronted '(opt ((control (comma-in-front path)) (punctuation ((after ","))))))
	    ;; Ruth slept, in contrast to Peter, in the garden.
	    ;; (At the end of the sentence the linearizer drops the second comma.)
	    (aside '(opt ((synt-funct #(under disjunct)) (punctuation ((before ",") (after ",")))))))
	`(def-alt ,(read-from-string
		    (concatenate 'string "map-" (string sem-role)
				 "-" (string synt-funct)))
	   (,(list (role '(gap #(under yes))))
	    ((control (eq ,place 'front)) ,(role '(position front) fronted))
	    ((control (eq ,place 'middle)) (complex none) ,(role aside))
	    ((control (member ,place '(end final))) ,(role '(position end) aside))
	    ;; This bed was slept in by Ruth.
	    ((control (eq ,place 'passive)))
	    ((control (eq ,place 'header)) ,(role '(position header) '(cat ((alt header-cat (address date))))))
	    ((control (not ,place))
	     (alt circum-place
	       (;; Ruth, on Monday, slept.   See parentheticals in parenthetical.lisp
		((control (member (below (leads-to ',path path) 'position) '(middle after-auxiliary)))
		 (complex none))
		;; An unknown position
		((control (not (member (below (leads-to ',path path) 'position) '(nil none front end header middle after-auxiliary))))
		 (parenthetical-refused yes)
		 (parenthetical-refused none))
		(,(role '(position given))
		 (alt circum-position-given (:index ,(path-append path '{position}))
		   ((,(role '(position front) fronted)
		     (alt front-place ,(place-branches path '(free-place 'front path) '(front))))
		    (,(role '(position end) aside)
		     (alt end-place ,(place-branches path '(free-place 'end path) '(end))))
		    (,(role '(position header) '(cat ((alt header-cat (address date)))))
		     (alt header-circum
		       (((control (free '{^ headers 1} path)) (headers ((1 ,(path-append '{^} path)))))
			((control (not (free '{^ headers 1} path))) (headers ((2 ,(path-append '{^} path)))))))))))
		((control (member (below (leads-to ',path path) 'position) '(nil none front end header)))
		 (alt circum-position-unspecified
		   (,@(place-branches path usual '(front) (role fronted))
		    ,@(place-branches path usual '(end final) (role aside))))))))))))))


(defmacro make-sent-adjunct (sem-role)
  (let ((qrel-conj (read-from-string
		    (concatenate 'string (string sem-role) "-qrel")))
	(map-alt (read-from-string
		  (concatenate 'string
                               "map-" (string sem-role) "-sent-adjunct")))
	(cat-alt (read-from-string
		  (concatenate 'string
                               "cat-" (string sem-role) "-sent-adjunct"))))
    `(def-alt ,(read-from-string
		(concatenate 'string (string sem-role) "-circum"))
       (:demo ,(concatenate 'string "Is there a "
			    (string sem-role)
			    " circumstantial?"))
       (((circum ((,sem-role none))))
	((circum ((,sem-role given)
		  (,sem-role ((:& ,qrel-conj)
			      (:! ,cat-alt)
			      (synt-funct #(external sent-adjunct-in-active))))))
	 (:! ,map-alt))))))


(defmacro make-disjunct (sem-role)
  (let ((qrel-conj (read-from-string
		    (concatenate 'string (string sem-role) "-qrel")))
	(map-alt (read-from-string
		  (concatenate 'string
                               "map-" (string sem-role) "-disjunct")))
	(cat-alt (read-from-string
		  (concatenate 'string
                               "cat-" (string sem-role) "-disjunct"))))
    `(def-alt ,(read-from-string
                (concatenate 'string (string sem-role) "-circum"))
       (:demo ,(concatenate 'string "Is there a "
			    (string sem-role)
			    " circumstantial?"))
       (((circum ((,sem-role none))))
	((circum ((,sem-role given)
		  ;; synt-funct is last, because a question waits for it and needs the preposition
		  (,sem-role ((:! ,cat-alt)
			      (synt-funct #(external disjunct-in-active))))))
	 (:! ,map-alt))))))


;; The pronoun for a role that is mostly a person.  (animate no) in the role or its np makes it a thing:
;; With whom did Ruth sleep?   With what did Ruth sleep?
(def-alt person-asked
  (((animate given))
   ((np ((animate given)))
    (animate {^ np animate}))
   ((question-pronoun ((animate yes))))))

;; The pronoun for a role that is mostly a place: To where did Ruth go?   To whom did Ruth go?
(def-alt place-asked
  (((animate #(under yes)))
   ((np ((animate #(under yes))))
    (animate {^ np animate}))
   ((question-pronoun ((lex ((alt (given #(external where-in-active))))))))))

;; The words of an adverbial.  If its noun phrase is the subject it has the words of that:
;; When did Ruth sleep?   What was slept in by Ruth?   (see passive.lisp)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun word-in-active (word)
    "The feature value for this word in make-qrel"
    (cond ((equal word "where") '#(external where-in-active))
	  ((equal word "when") '#(external when-in-active))
	  ((equal word "how") '#(external how-in-active))
	  ((equal word "why") '#(external why-in-active))
	  ((equal word "how far") '#(external how-far-in-active))
	  ((equal word "how long") '#(external how-long-in-active))
	  ((equal word "how often") '#(external how-often-in-active))
	  (t word))))

;; Macro to define stereotypical conjs grouping the features concerning
;; questions and relatives
;; With :q-pron person or thing and :rel-mark thing the pronoun is chosen in the grammar: whom, what, which.
;; person and thing say what the role mostly is.  With :q-pron place it is where, but whom for a person.
;; :q-prep is for an input without a preposition: the way in which Ruth slept.  Leave it out when the
;; role has the right one by default, with or without, as in accompaniment.
;; :rel-for are the prepositions that a marker like where stands for:
;; the house where Ruth slept (in, at or on it), but the house near which Ruth slept.
(defmacro make-qrel (sem-role &key (q-prep 'none)
			           (q-pron 'none)
             			   (rel-mark 'none)
				   (rel-for nil)
				   (q-embedded 'yes)
				   (rel-embedded (if rel-for 'no 'yes)))
  `(def-conj ,(read-from-string
               (concatenate 'string (string sem-role) "-qrel"))
     (alt question-prep
       (((control (and (stringp #@{^ prep lex}) (not #@{^ question-prep})))
	 (question-prep {^ prep}))
	((control (not (and (stringp #@{^ prep lex}) (not #@{^ question-prep}))))
	 (question-prep ((lex ((alt (given ,q-prep)))))))))
     ,@(case q-pron
	 (person '((:! person-asked)))
	 (place '((:! place-asked)))
	 (thing nil)
	 (t `((question-pronoun ((lex ((alt (given ,(word-in-active q-pron))))))))))
     (question-embedded ((alt (given ,q-embedded))))
     ,@(cond (rel-for
	      `((alt marker-for-preposition
		  (((control (or (preposition-only (leads-to '{^} path)) (stands-for-preposition #@{^} ',rel-for)))
		    (relative-marker ((lex ((alt (given ,(word-in-active rel-mark)))))))
		    (relative-embedded ((alt (given ,rel-embedded)))))
		   ((control (not (or (preposition-only (leads-to '{^} path)) (stands-for-preposition #@{^} ',rel-for))))
		    (relative-embedded yes))))))
	     ((eq rel-mark 'thing)
	      `((relative-embedded ((alt (given ,rel-embedded))))))
	     (t `((relative-marker ((lex ((alt (given ,(word-in-active rel-mark)))))))
		  (relative-embedded ((alt (given ,rel-embedded)))))))))


;; Putting punctuation in the header and capitalize the first constituent
;; after it.
(def-alt header
  (((headers none))
   ((headers given)
    (headers ((fset (1 2))))
    (alt last-header
      (((headers ((2 given)))
	(headers ((2 ((punctuation ((before ",") (after "--"))))))))
       ((headers ((1 given)))
	(headers ((1 ((punctuation ((after "--"))))))))))
    (alt next-to-header
      (((front-adverbial-1 given)
	(front-adverbial-1 ((punctuation ((capitalize yes))))))
       ((front-adverbial-2 given)
	(front-adverbial-2 ((punctuation ((capitalize yes))))))
       ;; Saturday -- This letter, the nurse opened.
       ((control (has-topic path))
	(topic-focus ((punctuation ((capitalize yes))))))
       ;; Saturday -- So did the nurse.
       ((control (and (not (has-topic path)) (eq (inversion-kind path) 'so)))
	(focusing-in-front ((punctuation ((capitalize yes))))))
       ;; Saturday -- It was the letter that the nurse opened.   What the nurse opened was the letter.
       ((control (and (has-cleft path) (wh-cleft (leads-to '{^} path))))
	(cleft-question ((punctuation ((capitalize yes))))))
       ((control (and (has-cleft path) (not (wh-cleft (leads-to '{^} path)))))
	(cleft-clause ((punctuation ((capitalize yes))))))
       ((control (not (or (has-topic path) (has-cleft path) (eq (inversion-kind path) 'so))))
	(complex none)
	(synt-roles ((subject given)
		     (subject ((punctuation ((capitalize yes))))))))
       ;; The same in the first conjunct
       ;; Saturday -- The more the nurse slept, the happier Ruth was.
       ((control (is-correlated (place-below (leads-to '{^} path) 'distinct 'car)))
	(distinct ((car ((correlation-focus ((punctuation ((capitalize yes))))))))))
       ((control (is-topicalized (place-below (leads-to '{^} path) 'distinct 'car)))
	(distinct ((car ((topic-focus ((punctuation ((capitalize yes))))))))))
       ((control (let ((conjunct (place-below (leads-to '{^} path) 'distinct 'car)))
		   (and (is-cleft conjunct) (wh-cleft conjunct))))
	(distinct ((car ((cleft-question ((punctuation ((capitalize yes))))))))))
       ((control (let ((conjunct (place-below (leads-to '{^} path) 'distinct 'car)))
		   (and (is-cleft conjunct) (not (wh-cleft conjunct)))))
	(distinct ((car ((cleft-clause ((punctuation ((capitalize yes))))))))))
       ((control (let ((conjunct (place-below (leads-to '{^} path) 'distinct 'car)))
		   (not (or (is-topicalized conjunct) (is-cleft conjunct) (is-correlated conjunct)))))
	(complex given)
	(alt complex-next-to-header (:wait {^ distinct car synt-roles})
	  (((distinct
	     ((car
	       ((synt-roles
		 ((subject given)
		  (subject ((punctuation ((capitalize yes))))))))))))
	   ((distinct
	     ((car
	       ((distinct
		 ((car
		   ((synt-roles
		     ((subject given)
		      (subject ((punctuation
                                 ((capitalize yes))))))))))))))))))))))))




;;=============================================================================
;; LOCATION predicate modifier, e.g., "Bo kissed her ON THE CHEEK."
;;=============================================================================
;;
(make-pred-modif location)

(def-alt cat-location-pred-adjunct (:index cat)
  (((cat pp)
    (ALT (((prep ((lex given))))
	  ((distinct ((car ((prep ((lex given)))))))))))
   ((cat adv))
   ((cat clause)
    (mood ((alt location-mood (bound-adverbial verbless))))
    (binder ((lex ((alt (given "where")))))))))

(make-map-pred-modif location)

(make-qrel location
           :q-pron "where" :rel-mark "where" :rel-for ("in" "at" "on") :q-embedded no)


;;=============================================================================
;; LOCATION circumstantial, e.g., "ON THE PLATFORM, Bo kissed her."
;;=============================================================================
;;
(make-sent-adjunct location)

(def-alt cat-location-sent-adjunct (:index cat)
  (((cat pp)
    (ALT (((prep ((lex given))))
	  ((distinct ((car ((prep ((lex given)))))))))))
   ((cat adv))
   ((cat #(under list)))    ;; after SURGE 2.3
   ((cat address))))

(make-map-circum location sent-adjunct)

;; A second location, like time2
(make-sent-adjunct location2)

(def-alt cat-location2-sent-adjunct
  (((:! cat-location-sent-adjunct))))

(make-map-circum location2 sent-adjunct)
(make-qrel location2
           :q-pron "where" :rel-mark "where" :rel-for ("in" "at" "on") :q-embedded no)


;; Note old formalism roles can't be scoped or controlled.
(def-alt on-loc (:demo "Is there a on-loc role (old input formalism)?")
  (((circum ((on-loc none))))
   ((circum ((on-loc given)
	     (location ((cat pp)
			(prep ((lex "on")))
			(np {^2 on-loc})))))
    (cset ((- {^ circum on-loc}))))))

(def-alt in-loc (:demo "Is there a in-loc role (old input formalism)?")
  (((circum ((in-loc none))))
   ((circum ((in-loc given)
	     (location ((cat pp)
			(prep ((lex "in")))
			(np {^2 in-loc})))))
    (cset ((- {^ circum in-loc}))))))

(def-alt at-loc (:demo "Is there a at-loc role (old input formalism)?")
  (((circum ((at-loc none))))
   ((circum ((at-loc given)
	     (location ((cat pp)
			(prep ((lex "at")))
			(np {^2 at-loc})))))
    (cset ((- {^ circum at-loc}))))))


;;=============================================================================
;; ORIGIN predicate modifier, e.g., "Bo called her FROM KANSAS CITY."
;;=============================================================================
;;
(make-pred-modif origin)

(def-alt cat-origin-pred-adjunct
    (((cat pp) (prep ((lex ((alt (given "from")))))))))

(make-map-pred-modif origin)

(make-qrel origin :q-prep "from" :q-pron place :rel-mark thing)

;; ORIGIN circumstantial, e.g., "FROM KANSAS CITY, Bo called her."
(make-sent-adjunct origin)

(def-alt cat-origin-sent-adjunct
  (((:! cat-origin-pred-adjunct))))

(make-map-circum origin sent-adjunct)

;; Note old formalism roles can't be scoped or controlled.
(def-alt from-loc (:demo "Is there a from-loc role (old input formalism)?")
  (((circum ((from-loc none))))
   ((circum ((from-loc given)))
    (pred-modif ((origin ((cat pp)
			  (np {^3 circum from-loc})))))
    (cset ((- {^ circum from-loc}))))))


;;=============================================================================
;; DESTINATION predicate modifier, e.g., "Bo sent a letter TO LOS ANGELES."
;;=============================================================================
;;
(make-pred-modif destination)

(def-alt cat-destination-pred-adjunct (:index cat)
  (((cat pp) (prep ((lex ((alt (given "to")))))))
   ((cat adv))
   ((cat clause)
    (mood bound-adverbial)
    (binder ((lex ((alt (given "where")))))))))

(make-map-pred-modif destination)

(make-qrel destination :q-prep "to" :q-pron place :rel-mark thing)

;; Note old formalism roles can't be scoped or controlled.
(def-alt to-loc (:demo "Is there a to-loc role (old input formalism)?")
  (((circum ((to-loc none))))
   ((circum ((to-loc given)))
    (pred-modif ((destination ((cat pp)
			       (np {^3 circum to-loc})))))
    (cset ((- {^ circum to-loc}))))))


;;=============================================================================
;; DIRECTION predicate modifier, e.g., "Bo slid DOWN."
;;=============================================================================
;;
(make-pred-modif direction)

(def-alt cat-direction-pred-adjunct (:index cat)
  (((cat pp) (prep ((lex ((alt (given "towards")))))))
   ((cat adv))
   ((cat common))))

(make-map-pred-modif direction)

(make-qrel direction :q-prep "towards" :q-pron place :rel-mark thing)


;;=============================================================================
;; PATH predicate modifier, e.g., "Bo came VIA DENVER."
;;=============================================================================
;;
(make-pred-modif path)

(def-alt cat-path-pred-adjunct
    (((cat pp) (prep ((lex ((alt (given "via")))))))))

(make-map-pred-modif path)

(make-qrel path :q-prep "via" :q-pron place :rel-mark thing)


;;=============================================================================
;; DISTANCE predicate modifier, e.g., "You came A LONG WAY."
;;=============================================================================
;;
(make-pred-modif distance)

;; Ruth ran far.  (adv after SURGE 2.3)
(def-alt cat-distance-pred-adjunct (((cat ((alt (measure common adv)))))))

(make-map-pred-modif distance)

(make-qrel distance :q-pron "how far" :q-embedded no :rel-embedded no)


;;=============================================================================
;; DISTANCE circumstantial, e.g., "ALL ACROSS THE COUNTRY, Tony biked."
;;=============================================================================
;;
(make-sent-adjunct distance)

(def-alt cat-distance-sent-adjunct (((cat pp)
				     (prep ((lex ((alt (given "for"))))))
				     (np ((cat ((alt (common measure)))))))))

(make-map-circum distance sent-adjunct)


;;=============================================================================
;; TIME adverbial, e.g., "LAST YEAR, Bo triumphed."
;;=============================================================================
;;
(make-sent-adjunct time)

(def-alt cat-time-sent-adjunct (:index cat)
  (((cat pp)
    (alt time-circum-pp
         (((prep ((lex given))))
          ((complex given)))))
   ((cat np))
   ((cat adv))
   ((cat date))
   ((cat clause)
    (alt time-circum-clause
         (((mood
            ((alt time-mood
                  (bound-adverbial present-participle
                                   past-participle verbless))))
           (binder ((lex ((alt (given "when")))))))
          ((complex given)))))
   ((cat list))))

(make-map-circum time sent-adjunct)

(make-qrel time
           :q-pron "when" :rel-mark "when" :rel-for ("in" "at" "on") :q-embedded no)

;; A second time  (after SURGE 2.3)
(make-sent-adjunct time2)

(def-alt cat-time2-sent-adjunct
  (((:! cat-time-sent-adjunct))))

(make-map-circum time2 sent-adjunct)
(make-qrel time2
           :q-pron "when" :rel-mark "when" :rel-for ("in" "at" "on") :q-embedded no)

;;=============================================================================
;; TIME pred-modif, e.g., "You filed LATE."
;; NOTE: There is a time pred-modif and a time adjunct (circum).
;;       "In 1986, you filed late."
;;=============================================================================
;;
(make-pred-modif time)

(def-alt cat-time-pred-adjunct (:index cat)
  (((cat pp)
    (alt time-circum-pp
         (((prep ((lex given))))
          ((complex given)))))
   ((cat np))
   ((cat adv))
   ((cat date))
   ((cat clause)
    (alt time-circum-clause
         (((mood
            ((alt time-mood
                  (bound-adverbial present-participle
                                   past-participle verbless))))
           (binder ((lex ((alt (given "when")))))))
          ((complex given)))))
   ((cat list))))

(make-map-pred-modif time)

;;=============================================================================
;; DURATION predicate modifier, e.g., "Bo stayed there FOREVER."
;;=============================================================================
;;
(make-pred-modif duration)

(def-alt cat-duration-pred-adjunct (:index cat)
  (((cat common)) ((cat measure)) ((cat adv))))

(make-map-pred-modif duration)
(make-qrel duration :q-prep "for" :q-pron "how long"
	             :rel-mark "during which" :rel-for ("for" "during"))

;;=============================================================================
;; DURATION adjunct (There is a duration adjunct and a duration pred-modif).
;;=============================================================================

(make-sent-adjunct duration)

(def-alt cat-duration-sent-adjunct (:index cat)
  (((cat pp)
    (alt cat-duration-pp
         (((prep ((lex ((alt (given "for"))))))
           (np ((cat ((alt (common measure)))))))
          ((complex given)))))
   ((cat clause)
    (alt cat-duration-clause
         (((mood ((alt duration-mood
                       (bound-adverbial present-participle
                                        past-participle verbless))))
           (binder ((lex given))))
          ((complex given)))))))

(make-map-circum duration sent-adjunct)


;;=============================================================================
;; FREQUENCY adverbial, e.g., "OFTEN, Bo suffered from injury."
;;=============================================================================
;;
(make-sent-adjunct frequency)

(def-alt cat-frequency-sent-adjunct (:index cat)
  (((cat pp) (prep ((lex given))))
   ((cat np))
   ((cat adv))))

(make-map-circum frequency sent-adjunct)
(make-qrel frequency :q-prep "at" :q-pron "how often" :rel-mark thing :q-embedded no)


;;====================------===================================================
;; CO-EVENT adverbial e.g.,
;; "GIVING THE LAKERS THEIR FIRST WIN, Magic had 14 assists."
;;=============================================================================
;;
(make-disjunct co-event)

;; At the end of the sentence a comma comes before a clause without a binder only:
;; Cook slowly, stirring consistently.  Ruth opened the letter without reading it.
;; (punctuation ((before ","))) in the co-event asks for one.
(def-alt cat-co-event-disjunct
  (((cat clause)
    (alt co-event-habitual (:index habitual)
      (((habitual none)
	(mood ((alt co-event-mood
                    (present-participle past-participle verbless))))
	(alt co-event-binder
	  (((binder none))
	   ((binder ((lex given)))
	    (:& no-comma-before)))))
       ((habitual #(under yes))
	(mood ((alt co-event-habitual-mood (bound-adverbial verbless))))
	(binder ((lex ((alt (given "whenever"))))))
	(:& no-comma-before)))))
   ;; With her back to the door, Ruth opened the letter.  (after SURGE 2.3)
   ((cat pp)
    (prep ((lex ((alt (given "with"))))))
    (:& no-comma-before))))

(def-conj no-comma-before
  (punctuation ((before ((alt (given none)))))))

(make-map-circum co-event disjunct)


;;=============================================================================
;; REASON adverbial e.g., "BECAUSE OF HIS INJURY, Bo did not play."
;;=============================================================================
;;
(def-alt reason-circum (:demo "Is there a reason adverbial?")
  (((circum ((reason none))))
   ((circum ((reason given)))
    (alt since-because
	(
	 ;; By default map it to a sentence-adjunct bound by "because"
	 ((circum
           ((reason ((:& reason-qrel)))
            (reason ((alt because-cat
                          (((cat clause)
                            (mood bound-adverbial)
                            (binder ((lex ((alt (given "because")))))))
                           ((cat pp)
                            (prep ((lex ((alt (given "because of")))))))))))))
	  (:! map-reason-sent-adjunct))

	 ;; But if it is a clause bound by "since" then map it to a disjunct
	 ((circum
           ((reason ((cat clause)
                     (mood bound-adverbial)
                     (binder ((cat #(under conj)) (lex #(under since))))))))
	  (:! map-reason-disjunct)))))))

(make-map-circum reason sent-adjunct)
(make-map-circum reason disjunct)

(make-qrel reason
           :q-pron "why" :rel-mark "why" :rel-for ("for") :q-embedded no)


;;=========================-===================================================
;; RESULT adverbial e.g.,
;; "Detroit waived Bo, TO SEE HIM FLOURISH WITH PHOENIX."
;;=============================================================================
;;
(make-disjunct result)

(make-map-circum result disjunct (last-place path))

(def-alt cat-result-disjunct
  (((cat clause)
    (alt result-mood (((mood bound-adverbial)
		       (binder ((lex ((alt (given "so")))))))
		      ((mood present-participle))
		      ((mood to-infinitive)
		       ;; Ruth woke only to fall asleep again.  (binder after SURGE 2.3)
		       (binder ((alt (none ((lex given))))))))))
   ;; Ruth had slept, hence the noise.
   ((cat adv))))


;;=========================-===================================================
;; OPPOSITION adverbial e.g., "AGAINST THE KNICKS, Jordan scored 37 points."
;;=============================================================================
;;
(make-sent-adjunct opposition)

(def-alt cat-opposition-sent-adjunct
  (((cat pp) (prep ((lex ((alt (given "against")))))))))

(make-map-circum opposition sent-adjunct)

(make-qrel opposition :q-pron person :q-prep "against" :rel-mark thing)


;;=========================-===================================================
;; ADDITION adverbial e.g., "They traded Smith AS WELL AS KIMBLE."
;;=============================================================================
;;
(def-alt addition-circum (:demo "Is there a addition adverbial?")
  (((circum ((addition none))))
   ((circum ((addition given)))
    (alt addition-cat
	(
	 ;; If it is a clause then map it as a sentence adjunct
	 ((circum ((addition ((cat clause)
			      (mood present-participle)
			      (binder ((lex ((alt (given "in addition to"))))))
			      (:& addition-qrel)))))
	  (:! map-addition-sent-adjunct))

	 ;; Ruth slept too.  (after SURGE 2.3)
	 ((circum ((addition ((cat adv)
			      (synt-funct sent-adjunct)
			      ;; Never "Too, Ruth slept", but "Besides, Ruth slept"
			      (alt addition-position
				(((lex "too")
				  (position end))
				 ((lex given))))))))
	  (:! map-addition-sent-adjunct))

	 ;; But if it is a PP then map it as a disjunct
	 ((circum ((addition ((cat pp)
			      (prep ((lex ((alt (given "in addition to"))))))))))
	  (:! map-addition-disjunct)))))))

(make-map-circum addition disjunct)
(make-map-circum addition sent-adjunct)

(make-qrel addition :q-pron thing :q-prep "in addition to" :rel-mark thing)


;;====================------===================================================
;; INCLUSION adverbial e.g.,
;; "Bo did everything to help, INCLUDING LENDING MONEY."
;;=============================================================================
;;
(make-disjunct inclusion)

(def-alt cat-inclusion-disjunct (:index cat)
  (((cat pp)
    (prep ((lex ((alt (given "including")))))))
   ((cat clause)
    (binder ((lex ((alt (given "including"))))))
    (mood present-participle))
   ((cat clause)
    (binder ((lex ((alt (given "including"))))))
    (mood verbless))))

(make-map-circum inclusion disjunct)

;;=============================================================================
;; MEANS predicate modifier, e.g., "Bo was treated SURGICALLY."
;;=============================================================================
;;
(make-pred-modif means)

(def-alt means-determiner
  ;; by car, but by the noon train, by my car, by two cars  (after SURGE 2.3)
  (((control (needs-determiner (leads-to '{^ np} path))))
   ((control (not (needs-determiner (leads-to '{^ np} path))))
    (np ((determiner none))))))

(def-alt cat-means-pred-adjunct (:index cat)
  (((cat adv))
   ((cat pp)
    (:! means-determiner)
    (prep ((lex ((alt (given "by")))))))))

(make-map-pred-modif means)

(make-qrel means :q-prep "by" :q-pron "how" :rel-mark thing :q-embedded no)


;;=============================================================================
;; MEANS circumstantial, e.g., "BY ACQUIRING HIM, they completed their roster."
;;=============================================================================
;;
(make-sent-adjunct means)

(def-alt cat-means-sent-adjunct
  (((cat clause)
    (mood ((alt means-mood (present-participle past-participle))))
    (binder ((lex ((alt (given "by")))))))
   ((cat pp)
    (:! means-determiner)
    (prep ((lex ((alt (given "by")))))))))

(make-map-circum means sent-adjunct)


;;=========================-===================================================
;; INSTRUMENT adverbial e.g., "Bo pushed WITH BOTH HANDS."
;;=============================================================================
;;
(make-pred-modif instrument)

(def-alt cat-instrument-pred-adjunct
  (((cat pp)
    (alt instrument-polarity
	(((instr-polarity +)
	  (prep ((lex ((alt (given "with")))))))
	 ((instr-polarity -)
	  (prep ((lex ((alt (given "without"))))))))))))

(make-map-pred-modif instrument)

(make-qrel instrument :q-pron "how" :rel-mark thing :q-embedded no)


;;=============================================================================
;; PURPOSE adverbial, e.g., "TO GAIN FREE-AGENCY, Bo sued."
;;=============================================================================
;;
(make-sent-adjunct purpose)

(def-alt cat-purpose-sent-adjunct (:index cat)
  (((cat pp)
    (prep ((lex ((alt (given "for")))))))
   ((cat clause)
    (mood bound-adverbial)
    ;; need to add here modality constraint
    ;; forcing presence of "would"
    (binder ((lex ((alt (given "so")))))))
   ((cat clause)
    (mood ((alt (to-infinitive for-to-infinitive))))
    (binder ((lex ((alt (given "in order" none)))))))))

(make-map-circum purpose sent-adjunct)

(make-qrel purpose :q-prep "for" :q-pron "why" :rel-mark thing :q-embedded no)


;;=============================================================================
;; BEHALF adverbial, e.g., "FOR THE LAKERS, Magic scored 29 points."
;;=============================================================================
;;
(make-sent-adjunct behalf)

(def-alt cat-behalf-sent-adjunct
    (((cat pp) (prep ((lex ((alt (given "for")))))))))

(make-map-circum behalf sent-adjunct)

(make-qrel behalf :q-pron person :q-prep "for" :rel-mark thing)


;;=============================================================================
;; ACCOMPANIMENT adverbial, e.g., "WITH HER, Bo would go anywhere."
;;=============================================================================
;;
(make-sent-adjunct accompaniment)

(def-alt cat-accompaniment-sent-adjunct
  (((cat pp)
    (alt accompaniment-polarity
	(((accomp-polarity +)
	  (prep ((lex ((alt with (given "with")))))))
	 ((accomp-polarity -)
	  (prep ((lex ((alt without (given "without"))))))))))))

(make-map-circum accompaniment sent-adjunct)

(make-qrel accompaniment :q-pron person :rel-mark thing)


;;=============================================================================
;; MANNER predicate modifier, e.g., "Bo kissed her WITH TENDERNESS."
;;=============================================================================
;;
(make-pred-modif manner)

(def-alt cat-manner-clause
  ;; Ruth opened it this way, the way she liked.  Ruth left smiling.  Ruth slept as she had promised.
  ;; (after SURGE 2.3)
  (((cat #(under np)))
   ((cat #(under clause))
    (mood ((alt (present-participle past-participle)))))
   ((cat #(under clause))
    (mood bound-adverbial)
    (binder ((lex ((alt (given "as")))))))))

;;;; MODIF 24 Dec 96: Added manner as adverbial as pred-modif as well.
(def-alt cat-manner-pred-adjunct
  (((cat pp) (prep ((lex ((alt (given "with")))))))
   ((cat adv))
   ((:! cat-manner-clause))))

(make-map-pred-modif manner)

(make-qrel manner :q-prep "in" :q-pron "how" :rel-mark thing :q-embedded no)


;;=============================================================================
;; MANNER circumstantial, e.g., "TENDERLY, Bo kissed her."
;;=============================================================================
;;
(make-sent-adjunct manner)

(def-alt cat-manner-sent-adjunct
  (((cat adv))
   ((cat pp) (prep ((lex ((alt (given "with")))))))
   ((:! cat-manner-clause))))

(make-map-circum manner sent-adjunct)


;;=============================================================================
;; CONDITION adverbial e.g., "IF IN SHAPE, Bo will be unstoppable."
;;=============================================================================
;;
(make-disjunct condition)

(def-alt cat-condition-disjunct
  (((cat clause)
    (mood ((alt condition-mood
	       (bound-adverbial past-participle verbless))))
    (alt cond-polarity (:index polarity)
      (((cond-polarity +)
	(binder ((lex ((alt (given "if")))))))
       ((cond-polarity -)
	(binder ((lex ((alt (given "unless"))))))))))))

;; Note:
;; should distinguish between real, predictive, hypothetical & counterfactual
;; conditions. But that requires to code subjunctive moods for adverbial &
;; represent tense coordination constraints.

(make-map-circum condition disjunct)


;;====================------===================================================
;; CONCESSIVE-CONDITION adverbial e.g., "ALTHOUGH INJURED, Bo started."
;;=============================================================================
;;
(make-disjunct concessive-condition)

(def-alt cat-concessive-condition-disjunct
  (((cat clause)
    (mood
     ((alt concessive-condition-mood
	  (bound-adverbial past-participle present-participle verbless))))
    (binder ((lex ((alt (given "even if")))))))))

;; Note: should distinguish between real, predictive & counterfactual
;; concessive-conditions.

(make-map-circum concessive-condition disjunct)


;;====================------===================================================
;; CONCESSION adverbial e.g., "ALTHOUGH INJURED, Bo started."
;;=============================================================================
;;
(make-disjunct concession)

(def-alt cat-concession-disjunct (:index cat)
  (((cat pp) (prep ((lex ((alt (given "in spite of")))))))
   ((cat adv))    ;; at least
   ((cat clause)
    (mood ((alt concession-mood
	       (bound-adverbial present-participle past-participle verbless))))
    (binder ((lex ((alt (given "although")))))))))

(make-map-circum concession disjunct)


;;====================------===================================================
;; CONTRAST adverbial e.g., "WHILE MAGIC WAS A GUARD, Bird was a forward."
;;=============================================================================
;;
(make-disjunct contrast)

(def-alt cat-contrast-disjunct (:index cat)
  (((cat pp) (prep ((lex ((alt (given "in contrast to")))))))
   ((cat clause)
    (mood bound-adverbial)
    (binder ((lex ((alt (given "whereas")))))))))

(make-map-circum contrast disjunct)


;;====================------===================================================
;; EXCEPTION adverbial e.g., "EXCEPT LAETTNER, all US Olympians were pro."
;;=============================================================================
;;
(make-disjunct exception)

(def-alt cat-exception-disjunct (:index cat)
  (((cat pp) (prep ((lex ((alt (given "except")))))))
   ((cat clause)
    (mood present-participle)
    (binder ((lex ((alt (given "except")))))))))

(make-map-circum exception disjunct)


;;====================------===================================================
;; SUBSTITUTION adverbial e.g., "INSTEAD OF JORDAN, Portland drafted Bowie."
;;=============================================================================
;;
(make-disjunct substitution)

(def-alt cat-substitution-disjunct (:index cat)
  (((cat pp) (prep ((lex ((alt (given "instead of")))))))
   ((cat clause)
    (mood ((alt (present-participle bare-infinitive))))
    (binder ((lex ((alt (given "rather than")))))))))

(make-map-circum substitution disjunct)


;;=============================================================================
;; COMPARISON predicate modifier, e.g., "Bo scored AS IF IN PEEK FORM."
;;=============================================================================
;;
(make-pred-modif comparison)

(def-alt cat-comparison-pred-adjunct  (:index cat)
  (;; Ruth sings like a bird.  (pp after SURGE 2.3)
   ((proc none)
    (cat pp)
    (prep ((lex ((alt (given "like")))))))
   ((cat clause)
    (mood ((alt (bound-adverbial present-participle past-participle
                 to-infinitive verbless))))
    (binder ((lex ((alt (given "as if")))))))))

(make-map-pred-modif comparison)

;; The nurse like whom Ruth sings
(make-qrel comparison :q-pron "how" :rel-mark thing :q-embedded no)


;;=============================================================================
;; COMPARISON circumstantial, e.g., "LIKE MIKE, he soared above the rim."
;;=============================================================================
;;
(make-sent-adjunct comparison)

(def-alt cat-comparison-sent-adjunct (:index cat)
  (((cat pp)
    (alt compar-polarity
	(((comp-polarity +)
	  (prep ((lex ((alt compar-prep+ (given "like")))))))
	 ((comp-polarity -)
	  (prep ((lex ((alt compar-prep- (given "unlike"))))))))))))

(make-map-circum comparison sent-adjunct)


;;=============================================================================
;; MATTER predicate modifier, e.g., "Bo talked to them ABOUT HIS CONTRACT."
;;=============================================================================
;;
(make-pred-modif matter)

(def-alt cat-matter-pred-adjunct (((cat pp) (prep ((lex ((alt (given "about")))))))))

(make-map-pred-modif matter)

(make-qrel matter :q-pron thing :q-prep "about" :rel-mark thing)


;;=============================================================================
;; MATTER circumstantial, e.g.,
;; "CONCERNING HIS CONTRACT, Bo talked to them soon."
;;=============================================================================
;;
(make-disjunct matter)

(def-alt cat-matter-disjunct
    (((cat pp) (prep ((lex ((alt (given "concerning")))))))))

(make-map-circum matter disjunct)


;;=========================-===================================================
;; STANDARD adverbial e.g., "FOR A 7 FOOTER, Divac handles the ball very well."
;;=============================================================================
;;
(make-disjunct standard)

(def-alt cat-standard-disjunct (((cat pp) (prep ((lex ((alt (given "for")))))))))

(make-map-circum standard disjunct)


;;=========================-===================================================
;; PERSPECTIVE adverbial e.g., "AS A FLOOR LEADER, Magic was incomparable."
;;=============================================================================
;;
(make-disjunct perspective)

(def-alt cat-perspective-disjunct
    (((cat pp) (prep ((lex ((alt (given "as")))))))))

(make-map-circum perspective disjunct)


;;=========================-===================================================
;; DOMAIN SPECIFIC ROLES
;; Score is specific to the NBA domain
;; Features concerning relative clauses whose scope would be the score role,
;; e.g., "The score by which Utah defeated the Knicks"
;; or concerning questions whose scope would be the score role, e.g.,
;; "By what score did Utah beat the Knicks?"
;; are ignored here, since not encountered in the NBA corpus
;;=============================================================================
;;
(def-alt score (:demo "Is there a score role?")
  (((pred-modif ((score none))))
   ((pred-modif ((score ((cat #(under score))))))
    (:! map-score-pred-adjunct))))

(make-map-pred-modif score)


;; ============================================================
(provide "adverbial")
;; ============================================================
