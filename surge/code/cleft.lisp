;;; -*- Mode:Lisp; Syntax:Common-Lisp; Package: -*-
;;; -----------------------------------------------------------------------
;;; File:         cleft.lisp
;;; Description:  Clefts: It was Ruth who opened the letter.  What Ruth opened was the letter.
;;; Author:       Michael Elhadad
;;; Created:      29 Dec 2026  SURGE 2.4 VERSION
;;; Modified:     30 Dec 2026: The subject of a passive with a preposition (said-part);
;;;                              after-cleft-focus: It was Ruth, however, who slept.
;;; -----------------------------------------------------------------------
;;; FUF - a functional unification-based text generation system. (Ver. 5.4)
;;;
;;; Copyright (c) 1987-2027 by Michael Elhadad.
;;;
;;; Released under the MIT License. See the file LICENSE.
;;; -----------------------------------------------------------------------

;; ============================================================
;; CLEFTS
;; ============================================================
;; ((cat clause) (tense past) (proc ((type material) (lex "open")))
;;  (partic ((agent ((cat proper) (lex "Ruth"))) (affected ((cat common) (lex "letter")))))
;;  (cleft ((on {^2 partic agent}))))                                   It was Ruth who opened the letter.
;;
;; on             : path to a participant, or to a role of circum or pred-modif
;; type           : it (the default), or wh: What Ruth opened was the letter.
;; tense          : of It was.  Without it: past if the clause is past, otherwise present
;; polarity       : It wasn't Ruth who opened the letter.  That of the clause: It was Ruth who didn't open it.
;; epistemic-modality, deontic-modality : It must have been Ruth who opened the letter.
;; (mood yes-no) in the clause          : Was it Ruth who opened the letter?
;;
;; The clause is unified like the statement without a cleft.  cleft-clause (It was) is a clause of its own.  The
;; phrase that is moved (cleft-phrase) has (moved yes): the linearizer does not say it in its place, but where
;; moved-here leads to it (cleft-focus).
;; An input that cannot be said as it is given fails (see moved-phrase).

(in-package "FUG5")

(defun has-cleft (path)
  "(control (has-cleft path))"
  (is-cleft (leads-to '{^} path)))

(defun is-cleft (clause)
  (not (member (below clause 'cleft) '(nil no))))

(defun wh-cleft (clause)
  "What Ruth opened was the letter."
  (eq (below clause 'cleft 'type) 'wh))

(defun cleft-role (on clause)
  "The role in the clause of what is moved: subject, object ... are participant.   nil if it is only a part of a role:
   a describer, a possessor, a conjunct, or something in a relative or adverbial clause
   participant                It was the letter that Ruth opened.   It was Sam that she wants to invite.
   time, location, reason ... It was on Monday that Ruth slept."
  (labels ((role (arcs place top)
	     (let ((below (path-append place (make-path :l (subseq arcs 0 (min 2 (length arcs))))))
		   (rest (nthcdr 2 arcs)))
	       (cond ((null (second arcs)) nil)
		     ((member (first arcs) '(participants partic lexical-roles lex-roles oblique synt-roles))
		      (cond ((or (null rest) (equal rest '(np))) 'participant)
			    ((subsume 'clause (below below 'cat)) (role rest below nil))))
		     ((or (member (first arcs) '(predicate-modifiers pred-modif))
			  (and top (member (first arcs) '(circumstances circum))))
		      (and (or (null rest) (equal rest '(np))) (second arcs)))))))
    (if (and (preposition-only (path-butlast on)) (inside on clause))
	'participant		; It was this bed that was slept in.
      (and (inside on clause)
	 (role (nthcdr (length (path-l clause)) (path-l on)) clause t)))))

(defun own-or-shared (np feature)
  "Gender, person or number of a noun phrase: its own, that of its index, or that of the phrase that shares it"
  (or (below np feature)
      (below np 'index feature)
      (below np 'semantics 'index feature)
      (and (index-from (gdp *input* np))
	   (let ((other (path-butlast (leads-to (index-path np) nil))))
	     (below (if (eq (car (path-last other)) 'semantics) (path-butlast other) other) feature)))))

(defun person (np)
  "Is it a person?   It was Ruth who slept.   It was the letter that was open."
  (or (eq (below np 'animate) 'yes)
      (and (null (below np 'animate))
	   (or (subsume 'masculine (own-or-shared np 'gender))
	       (subsume 'feminine (own-or-shared np 'gender))
	       (and (subsume 'personal-pronoun (below np 'cat)) (not (is-it np)))
	       (person-inside np nil)))))

(defun is-it (np)
  "Is it the pronoun it?   *It is it that Ruth opened.   Not if its head is not said: whose letter this is"
  (and (or (subsume 'personal-pronoun (below np 'cat))
	   (eq (below np 'cat) 'pronoun))
       (not (eq (below np 'head 'gap) 'yes))
       (not (eq (below np 'animate) 'yes))
       (member (below np 'lex) '(nil "it") :test #'equal)
       (member (own-or-shared np 'gender) '(nil neuter))
       (member (own-or-shared np 'person) '(nil third))
       (member (own-or-shared np 'number) '(nil singular))))

(defun cleft-np (np)
  "Can this participant stand after It was, or at the end of What Ruth opened was?   Not it and not an adjective:
   *It was tired that Ruth was."
  (let ((cat (below np 'cat)))
    (not (or (is-it np)
	     (subsume 'ap cat)
	     (subsume 'adj cat)
	     (and (null cat) (eq (car (path-last np)) 'attribute))))))

(defun question-word-for (phrase role)
  "The word that starts a cleft with (type wh), or nil.   What Ruth opened, where she slept, when she slept"
  (let ((cat (below phrase 'cat)))
    (case role
      (participant (and (not (subsume 'pp cat)) (not (person phrase)) "what"))
      (time "when")
      ((location at-loc in-loc on-loc) "where"))))

(defun moved-phrase (clause)
  "The absolute path of the phrase that the cleft moves, with its preposition, or nil if the cleft cannot be said"
  (let* ((on (said-part (place-below clause 'cleft 'on)))
	 (role (and (gdp *input* on) (not (eq (gdp *input* on) 'none)) (cleft-role on clause)))
	 (up (path-butlast on))
	 (phrase (cond ((and (eq (car (path-last on)) 'np) (below up 'prep) (not (preposition-only up))) up)
		       (t (or (prepositional-phrase-of on clause) on))))
	 (cat (below phrase 'cat))
	 (mood (below clause 'mood))
	 (wh (wh-cleft clause)))
    (and role
	 (every #'(lambda (pair)
		    (member (car pair) '(on type tense polarity epistemic-modality deontic-modality)))
		(gdp *input* (path-extend clause 'cleft)))
	 (member (below clause 'cleft 'type) '(nil it wh))
	 (member (below clause 'cleft 'polarity) '(nil positive negative))
	 ;; Not in a command, a question with a word, a relative clause, or without a finite verb
	 (null (below clause 'scope))
	 (or (eq mood 'declarative)
	     (and (eq mood 'yes-no) (not wh))	; Was it Ruth who opened the letter?
	     (and (subsume 'bound mood) (not (eq mood 'bound-nominal-subjunctive))))
	 (not (eq (below clause 'verb-fronted) 'yes))
	 (not (eq (below clause 'synt-roles 'object 'fronted) 'yes))
	 ;; There was a letter
	 (not (and (eq role 'participant) (subsume 'existential (below clause 'process-type))))
	 (is-said on)
	 (not (left-out-agent on clause))
	 (not (before-the-verb phrase clause))
	 ;; *It was the letter that opening surprised Ruth.
	 (or (not (in-subject on clause))
	     (some #'(lambda (place) (path-equal place (place-below clause 'synt-roles 'subject))) (list on phrase)))
	 (if (eq role 'participant)
	     (cleft-np on)
	   ;; *It was, so he stayed at home, that Peter was tired.   *It was since he was tired that Peter slept.
	   (not (or (eq (below phrase 'synt-funct) 'disjunct)
		    (and (eq role 'reason) (equal (below phrase 'binder 'lex) "since")))))
	 (if wh
	     (question-word-for phrase role)
	   ;; *It was to open the letter that Ruth wanted.   But: It was opening the letter that surprised Ruth.
	   ;; *It is whose letter this is that Ruth knows.
	   (not (and (eq role 'participant)
		     (or (and (subsume 'clause cat) (not (eq (below phrase 'mood) 'present-participle)))
			 (eq (below phrase 'head 'gap) 'yes)))))
	 phrase)))

(defun taken-from (clause &rest features)
  "What clauses above this one move out of it: a list of absolute paths.  features say how: scope (a question or a
   relative clause), cleft, topic.   What does Peter know that Ruth opened?   The letter, Peter knows that Ruth opened."
  (let ((arcs (path-l clause)))
    (loop for n from 0 below (length arcs)
	  for above = (make-path :l (subseq arcs 0 n))
	  append (loop for feature in features
		       for arcs-to = (if (eq feature 'scope) '(scope) (list feature 'on))
		       for moved = (said-part (apply #'place-below above arcs-to))
		       when (and (apply #'below above arcs-to)
				 (inside moved clause)
				 (not (path-equal moved clause)))
			 collect moved))))

(defun wrongly-taken (clause)
  "Does a cleft or a topic above this clause move something out of it that cannot be moved?  It is known only here.
   the subject, or a part of it   *Ruth, Peter said that slept.   *Peter, Ruth wants for to open the letter.
   the agent that is not said     *It was Ruth that Peter knows that the letter was opened.
   in there was a letter          *A letter, Peter knows that there was."
  (some #'(lambda (moved)
	    (or (in-subject moved clause)
		(left-out-agent moved clause)
		(and (subsume 'existential (below clause 'process-type))
		     (not (inside moved (place-below clause 'predicate-modifiers))))))
	(taken-from clause 'cleft 'topic)))

(defun still-said (role path)
  "Is this constituent the topic, or moved by a cleft or a topic above the clause?  Then verb phrase ellipsis does not
   leave it out: This letter, Ruth didn't.   It's this letter that Peter knows that Ruth didn't.
   (control (still-said '{^ synt-roles object} path))"
  (let ((clause (leads-to '{^} path)) (place (leads-to role path)))
    (or (preposition-only place)		; This bed was, for: slept in.
	(in-topic place clause)
	(some #'(lambda (moved) (inside place moved)) (taken-from clause 'cleft 'topic)))))

(defun cleft-possible (path)
  "Also not if a cleft or a topic above has moved the phrase already.   (control (cleft-possible path))"
  (let* ((clause (leads-to '{^} path)) (phrase (moved-phrase clause)))
    (and phrase
	 (not (wrongly-taken clause))
	 (notany #'(lambda (moved) (or (inside phrase moved) (inside moved phrase))) (taken-from clause 'cleft 'topic))
	 phrase)))

(defun cleft-phrase-of (path)
  "For (cleft-phrase #(external cleft-phrase-of))"
  (moved-phrase (leads-to (path-butlast path) nil)))

(defun moves-subject (clause)
  "Does the cleft move the subject of the clause itself?"
  (and (is-cleft clause)
       (path-equal (said-part (place-below clause 'cleft 'on)) (place-below clause 'synt-roles 'subject))))

(defun moves-recipient (path)
  "It was to Sam that Ruth gave the letter.   To Sam, Ruth gave the letter.   But not: It was Sam who was given
   the letter.   (control (moves-recipient path))"
  (let ((clause (leads-to '{^} path)))
    (and (or (is-cleft clause) (is-topicalized clause))
	 (not (eq (below clause 'process 'voice) 'passive))
	 (not (path-equal (place-below clause 'focus) (place-below clause 'oblique 2)))
	 (path-equal (if (is-cleft clause) (place-below clause 'cleft 'on) (place-below clause 'topic 'on))
		     (place-below clause 'oblique 2)))))

(defun needs-cleft (path)
  "Has the clause a cleft, or does the cleft above it make it fail?   (control (needs-cleft path))"
  (or (has-cleft path) (wrongly-taken (leads-to '{^} path))))

(defun cleft-objective (path)
  "It's me who opened the letter, but with (formality formal): It is I   (control (cleft-objective path))"
  (let ((clause (leads-to '{^} path)))
    (and (moves-subject clause)
	 (informal clause)
	 (not (subsume 'clause (below clause 'synt-roles 'subject 'cat))))))

(defun cleft-third-person (path)
  "It's me who is tired, but: It is I who am tired.  It's you who are tired.
   What is open is the letters.   (control (cleft-third-person path))"
  (let ((clause (leads-to '{^} path)))
    (and (moves-subject clause)
	 (or (wh-cleft clause)
	     (and (informal clause)
		  (subsume 'first (own-or-shared (place-below clause 'synt-roles 'subject) 'person))
		  (not (subsume 'plural (own-or-shared (place-below clause 'synt-roles 'subject) 'number))))))))

(defun cleft-past (path)
  "Is it It was, if the input does not say it?   It was Ruth who opened the letter.
   But: It's Ruth who has opened the letter.  It's Ruth who must have opened the letter."
  (let ((clause (leads-to '{^} path)))
    (and (member (below clause 'process 'tense)
		 '(past past-perfect past-progressive past-perfect-progressive))
	 (null (below clause 'epistemic-modality))
	 (null (below clause 'deontic-modality)))))

(defun cleft-who (path)
  "who for a person that is the subject, that for all others:   It was Ruth who slept.  It was Ruth that Peter saw."
  (let* ((clause (leads-to '{^} path)) (phrase (moved-phrase clause)))
    (and (moves-subject clause) (person phrase))))

(defun cleft-question-word (path)
  "For (cleft-question ((lex #(external cleft-question-word))))"
  (let* ((clause (leads-to (path-butlast path 2) nil)) (on (said-part (place-below clause 'cleft 'on))))
    (question-word-for (moved-phrase clause) (cleft-role on clause))))

;; ------------------------------------------------------------
;; The grammar.  The branches exclude each other: another one for a clause without a cleft would double the search.
;; ------------------------------------------------------------

;; For a simple clause, when its subject and the places of its adverbials are known
(def-alt cleft
  (((control (not (needs-cleft path))))
   ((control (needs-cleft path))
    (alt cleft-possible
      (((control (cleft-possible path))
	(cset ((- cleft cleft-focus) (+ cleft-clause)))
	(cleft-phrase #(external cleft-phrase-of))
	(cleft-phrase ((moved yes)))
	(cleft-focus ((pattern (moved-here))
		      (moved-here {^2 cleft-phrase})))
	;; It was.  The phrase follows it, so it has nothing there itself.
	(cleft-clause ((cat clause)
		       (epistemic-modality {^2 cleft epistemic-modality})
		       (deontic-modality {^2 cleft deontic-modality})
		       (polarity {^2 cleft polarity})
		       (tense {^2 cleft tense})
		       (proc ((type ascriptive) (mode equative)))
		       (partic ((identifier ((cat phrase) (lex "")))))))
	(alt cleft-tense
	  (((control #@{^ cleft tense}))
	   ((control (and (not #@{^ cleft tense}) (cleft-past path)))
	    (cleft-clause ((tense past))))
	   ((control (not (or #@{^ cleft tense} (cleft-past path))))
	    (cleft-clause ((tense present))))))
	(alt cleft-type
	  (((control (not (wh-cleft (leads-to '{^} path))))
	    (:& it-cleft))
	   ((control (wh-cleft (leads-to '{^} path)))
	    (:& what-cleft)))))
       ;; Fail without trying another voice: see define-bk-class in gr-modular.lisp
       ((control (not (cleft-possible path)))
	(cleft-refused yes)
	(cleft-refused none)))))))

;; It was Ruth who opened the letter.
(def-conj it-cleft
  (cleft-clause ((partic ((identified ((cat personal-pronoun) (gender neuter)))))))
  (alt cleft-mood
    (((control (eq #@{^ mood} 'yes-no))
      (cleft-clause ((mood yes-no))))
     ((control (not (eq #@{^ mood} 'yes-no)))
      (cleft-clause ((mood declarative))))))
  (cleft-marker ((cat phrase)))
  (alt cleft-marker
    (((control (cleft-who path))
      (cleft-marker ((lex "who"))))
     ((control (not (cleft-who path)))
      (cleft-marker ((lex "that"))))))
  (pattern (dots front-adverbial-2 dots cleft-clause cleft-focus after-cleft-focus cleft-marker dots start dots)))

;; What Ruth opened was the letter.
(def-conj what-cleft
  (cleft-question ((cat phrase)
		   (lex #(external cleft-question-word))))
  (cleft-clause ((mood declarative)
		 (partic ((identified ((cat personal-pronoun) (gender neuter) (gap yes)))))))
  (cleft-end ((pattern (clause focus))
	      (clause {^2 cleft-clause})
	      (focus {^2 cleft-focus})))
  (cset ((- cleft-end)))
  (pattern (dots front-adverbial-2 dots cleft-question dots start dots)))


;; ============================================================
(provide "cleft")
;; ============================================================
