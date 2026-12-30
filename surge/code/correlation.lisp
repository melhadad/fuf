;;; -*- Mode:Lisp; Syntax:Common-Lisp; Package: -*-
;;; -----------------------------------------------------------------------
;;; File:         correlation.lisp
;;; Description:  Comparative correlation: The more Ruth sleeps, the happier she is.
;;; Author:       Michael Elhadad
;;; Created:      30 Dec 2026  SURGE 2.4 VERSION
;;; Modified:
;;; -----------------------------------------------------------------------
;;; FUF - a functional unification-based text generation system. (Ver. 5.4)
;;;
;;; Copyright (c) 1987-2027 by Michael Elhadad.
;;;
;;; Released under the MIT License. See the file LICENSE.
;;; -----------------------------------------------------------------------

;; ============================================================
;; COMPARATIVE CORRELATION
;; ============================================================
;; ((cat clause) (complex comparative-correlation)
;;  (distinct ~(((cat clause) (proc ((type material) (effective no) (lex "sleep")))
;;               (partic ((agent ((cat proper) (lex "Ruth"))))))
;;              ((cat clause) (proc ((type ascriptive)))
;;               (partic ((carrier ((cat personal-pronoun) (gender feminine)))
;;                        (attribute ((cat ap) (lex "happy") (comparative yes)))))))))
;;                                                                  The more Ruth sleeps, the happier she is.
;;
;; There are two members, the condition first.  In each of them a phrase with (comparative yes) is in front, after the:
;;   an adjective, an adverb or a noun phrase, also in an infinitive:  the more letters Ruth wants to open
;;   If there are several, scope says which:                           (scope {^ partic affected})
;;   If there is none, it is the more:                                 the more Ruth sleeps
;; A member can be a conjunction of such clauses, or only an adjective or adverb phrase:  The more, the better.
;;
;; complex.lisp gives (correlated yes) to the members.  The phrase that is moved (correlation-phrase) has (moved yes), as
;; in cleft.lisp and topic.lisp: the linearizer says it only where moved-here leads to it (correlation-focus).
;; An input that cannot be said as it is given fails (see correlation-of).

(in-package "FUG5")

(defun is-correlated (clause)
  "Is the clause at this absolute path a member of a comparative correlation?"
  (eq (below clause 'correlated) 'yes))

(defun has-correlation (path)
  "(control (has-correlation path))"
  (is-correlated (leads-to '{^} path)))

(defun comparative-phrase (place)
  "Is it an adjective, an adverb or a noun phrase with (comparative yes), or a conjunction of them?
   happier, less happy, more quickly, more letters, older and wiser"
  (and (consp (gdp *input* place))
       (some #'(lambda (type) (subsume type (below place 'cat))) '(ap adv np))
       (if (below place 'complex)
	   (let ((members (members place)))
	     (and members (every #'(lambda (member)
				     (or (comparative-phrase member)
					 (and (null (below member 'cat)) (subsume 'yes (below member 'comparative)))))
				 members)))
	 (subsume 'yes (below place 'comparative)))))

(defun comparative-inside (place)
  "Is there a comparative that cannot be in front with the?   a bigger garden, with more letters"
  (and (consp (gdp *input* place))
       (or (subsume 'yes (below place 'describer 'comparative))
	   (let ((np (place-below place 'np)))
	     (and (subsume 'pp (below place 'cat))
		  (or (comparative-phrase np) (comparative-inside np)))))))

(defparameter *adverb-slots* '(adverb pre-adverb internal-adverb post-adverb)
  "The more often Ruth sleeps, with (adverb ((lex \"often\") (comparative yes)))")

(defun phrases-of (clause)
  "The absolute paths of the participants and adverbials of a clause, and of those of an infinitive in it:
   Ruth wants to open the letter"
  (let ((places nil))
    ;; An infinitive is not unified yet: it has only the names of the input
    (dolist (group '(participants partic lexical-roles circumstances circum predicate-modifiers pred-modif))
      (let ((roles (below clause group)))
	(when (consp roles)
	  (dolist (pair roles)
	    (when (and (consp pair) (symbolp (first pair)) (not (member (first pair) '(fset cset pattern))))
	      (let ((place (place-below clause group (first pair))))
		(when (and (inside place clause) (consp (gdp *input* place)))
		  (pushnew place places :test #'path-equal))))))))
    (dolist (slot *adverb-slots*)
      (when (consp (below clause slot))
	(pushnew (place-below clause slot) places :test #'path-equal)))
    (loop for place in (reverse places)
	  append (if (and (subsume 'clause (below place 'cat))
			  (not (below place 'complex))
			  (or (subsume 'non-finite (below place 'mood))
			      (and (null (below place 'mood)) (below place 'controlled))))
		     (phrases-of place)
		   (list place)))))

(defun clauses-between (place clause)
  "The clauses in which this constituent is, below this clause"
  (remove-if #'(lambda (around) (path-equal around clause)) (clauses-around place clause)))

(defun can-be-correlated (phrase clause)
  "Can this phrase be in front, after the?   Not: happier than Peter, as happy, much happier, two more letters, with
   more letters"
  (flet ((plain (phrase)
	   (and (null (below phrase 'comparison))
		(if (subsume 'np (below phrase 'cat))
		    (null (below phrase 'cardinal))
		  (and (not (subsume 'equal (below phrase 'polarity)))
		       (null (below phrase 'modifier)))))))
    (and (comparative-phrase phrase)
	 (if (below phrase 'complex) (every #'plain (members phrase)) (plain phrase))
	 (or (null clause)
	     (and (or (cleft-role phrase clause)
		      (some #'(lambda (slot) (path-equal phrase (place-below clause slot))) *adverb-slots*))
		  (not (prepositional-phrase-of phrase clause))
		  (not (eq (car (path-last phrase)) 'np))
		  (not (eq (below phrase 'gap) 'yes))
		  (not (left-out-agent phrase clause))
		  (not (before-the-verb phrase clause))
		  (or (not (in-subject phrase clause))
		      (path-equal phrase (place-below clause 'synt-roles 'subject)))
		  ;; The same in the clauses around the phrase
		  (notany #'(lambda (around)
			      (or (in-subject phrase around)
				  (left-out-agent phrase around)
				  (prepositional-phrase-of phrase around)
				  (eq (below around 'quoted) 'yes)))
			  (clauses-between phrase clause)))))))

(defun alone-in-front (phrase clause)
  "Is there no focusing adverb on the phrase in front, and nothing else in front?   *The more on Monday Ruth sleeps
   *The happier Ruth is even, for even happier.   Yes and oh belong to the whole: Yes, the more Ruth sleeps, ..."
  (and (null (adverbials-in-front clause))
       (null (below clause 'headers 1))
       (null (below clause 'response))
       (notany #'(lambda (feature) (and (below clause feature) (member (below clause feature 'position) '(nil front))))
	       '(interjection addressee))
       (or (eq phrase 'more)
	   (notany #'(lambda (name)
		       (and (below clause name 'on) (inside (said-part (place-below clause name 'on)) phrase)))
		   '(focusing-1 focusing-2 focusing-3)))))

(defun correlation-of (clause)
  "The absolute path of the phrase that is in front, more if it is only the more, or nil if the clause cannot be said"
  (let* ((asked (below clause 'scope))
	 (phrases (phrases-of clause))
	 (comparatives (remove-if-not #'comparative-phrase phrases))
	 (phrase (cond (asked (place-below clause 'scope))
		       ((null comparatives) (if (some #'comparative-inside phrases) nil 'more))
		       ((null (rest comparatives)) (first comparatives)))))
    (and phrase
	 (eq (below clause 'mood) 'declarative)
	 (not (is-cleft clause))
	 (not (is-topicalized clause))
	 (not (eq (below clause 'inversion) 'yes))
	 (member (below clause 'tag) '(nil no))
	 (not (eq (below clause 'verb-fronted) 'yes))
	 (not (eq (below clause 'verb-phrase-ellipsis) 'yes))
	 (not (eq (below clause 'synt-roles 'object 'fronted) 'yes))
	 (alone-in-front phrase clause)
	 (null (taken-from clause 'scope 'cleft 'topic))
	 (or (eq phrase 'more) (can-be-correlated phrase clause))
	 phrase)))

(defun correlation-phrase-of (path)
  "For (correlation-phrase #(external correlation-phrase-of))"
  (correlation-of (leads-to (path-butlast path) nil)))

(defun has-the (phrase)
  "Has this noun phrase the article itself?   the more letters, but not: more of the letters, more letters"
  (and (not (eq phrase 'more))
       (subsume 'np (below phrase 'cat))
       (subsume 'yes (below phrase 'definite))
       (not (subsume 'yes (below phrase 'partitive)))))

(defun short-member (member)
  "Is this member of a correlation a phrase, not a clause?   The more, the better.
   (control (short-member (leads-to '{^ constituent1} path)))"
  (not (subsume 'clause (or (below member 'cat) 'clause))))

(defun members-can-correlate (path)
  "Are there two members, and is each of them a clause, or an adjective or adverb phrase with a comparative?
   Not with a conjunction or a word before the first.   (control (members-can-correlate path))"
  (let* ((complex (leads-to '{^} path)) (members (members complex)))
    (and (= (length members) 2)
	 (not (is-correlated complex))
	 (null (below complex 'conjunction))
	 (null (below complex 'pre-conj))
	 (every #'(lambda (member)
		    (or (not (short-member member))
			(and (not (subsume 'np (below member 'cat)))
			     (can-be-correlated member nil))))
		members)
	 ;; A statement, or a clause with that
	 (null (below complex 'scope))
	 (or (null (below complex 'mood))
	     (eq (below complex 'mood) 'declarative)
	     (subsume 'bound-nominal-declarative (below complex 'mood))
	     (eq (below complex 'mood) 'bound-nominal)))))

;; ------------------------------------------------------------
;; The grammar.  In one alt with clefts and topics: see cleft-topic-inversion-parenthetical-and-tag in clause.lisp.
;; ------------------------------------------------------------

;; For a simple clause, when its subject and the places of its adverbials are known
(def-alt correlation
  (((control (not (has-correlation path))))
   ((control (has-correlation path))
    (alt correlation-possible
      (((control (eq (correlation-of (leads-to '{^} path)) 'more))
	(cset ((- correlation-focus)))
	(correlation-focus ((pattern (the more))
			    (the ((cat phrase) (lex "the")))
			    (more ((cat adv) (lex "more")))))
	(pattern (dots correlation-focus dots start dots)))
       ((control (not (member (correlation-of (leads-to '{^} path)) '(nil more))))
	(cset ((- correlation-focus)))
	(correlation-phrase #(external correlation-phrase-of))
	(correlation-phrase ((moved yes)))
	(correlation-focus ((moved-here {^2 correlation-phrase})))
	(alt correlation-the
	  (((control (has-the (correlation-of (leads-to '{^} path))))
	    (correlation-focus ((pattern (moved-here)))))
	   ((control (not (has-the (correlation-of (leads-to '{^} path)))))
	    (correlation-focus ((pattern (the moved-here))
				(the ((cat phrase) (lex "the")))))
	    ;; The more letters Ruth opens: not the letters.  A noun phrase that does not say it would have its own article.
	    (alt correlation-definite
	      (((control (subsume 'np #@{^ correlation-phrase cat}))
		(correlation-phrase ((definite no))))
	       ((control (not (subsume 'np #@{^ correlation-phrase cat})))))))))
	(pattern (dots correlation-focus dots start dots)))
       ;; Fail without trying another voice: see define-bk-class in gr-modular.lisp
       ((control (null (correlation-of (leads-to '{^} path))))
	(correlation-refused yes)
	(correlation-refused none)))))))


;; ============================================================
(provide "correlation")
;; ============================================================
