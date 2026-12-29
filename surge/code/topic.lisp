;;; -*- Mode:Lisp; Syntax:Common-Lisp; Package: -*-
;;; -----------------------------------------------------------------------
;;; File:         topic.lisp
;;; Description:  Topicalization: This letter, Ruth opened.
;;; Author:       Michael Elhadad
;;; Created:      29 Dec 2026  SURGE 2.4 VERSION
;;; Modified:
;;; -----------------------------------------------------------------------
;;; FUF - a functional unification-based text generation system. (Ver. 5.4)
;;;
;;; Copyright (c) 1987-2027 by Michael Elhadad.
;;;
;;; Released under the MIT License. See the file LICENSE.
;;; -----------------------------------------------------------------------

;; ============================================================
;; TOPICALIZATION
;; ============================================================
;; ((cat clause) (tense past) (proc ((type material) (lex "open")))
;;  (partic ((agent ((cat proper) (lex "Ruth"))) (affected ((cat common) (distance near) (lex "letter")))))
;;  (topic ((on {^2 partic affected}))))                                This letter, Ruth opened.
;;
;; on : path to a participant or to a role of pred-modif, also in a clause inside this one:
;;      The letter, Ruth wants to open.
;;
;; For a role of circum there is front-adverbial-1 (see adverbial.lisp).
;; The phrase that is moved (topic-phrase) has (moved yes), as in cleft.lisp: the linearizer says it only where
;; moved-here leads to it (topic-focus), before the subject and after all else that is in front:
;;      However, on Monday, this letter, Ruth opened.
;; An input that cannot be said as it is given fails (see topic-of).

(in-package "FUG5")

(defun is-topicalized (clause)
  "Has the clause at this absolute path a topic?  Also if it is a path that leads to nothing: such an input fails"
  (let ((clause (leads-to clause nil)))
    (or (not (member (below clause 'topic) '(nil no none)))
	(not (path-equal (place-below clause 'topic) (path-extend clause 'topic))))))

(defun has-topic (path)
  "(control (has-topic path))"
  (is-topicalized (leads-to '{^} path)))

(defun in-topic (constituent clause)
  "Is this constituent in the topic of this clause?  Both are absolute paths, as given by leads-to."
  (and (is-topicalized clause)
       (below clause 'topic 'on)
       (let ((on (place-below clause 'topic 'on)))
	 (or (inside constituent on)
	     (let ((phrase (prepositional-phrase-of on clause)))
	       (and phrase (inside constituent phrase)))))))

(defun clauses-around (place top)
  "The clauses around this constituent, the nearest one first, up to the clause top, which is the last one"
  (loop for up = place then (path-butlast up)
	when (and (not (path-equal up place))
		  (or (path-equal up top) (subsume 'clause (below up 'cat))))
	  collect up
	until (or (path-null up) (path-equal up top))))

(defun needs-inversion (np)
  "Must the subject and the verb be inverted after this phrase?   *Nothing, Ruth opened.   *Only this letter, Ruth
   opened.   With only in focusing-1 see focusing-place."
  (or (negative-np np t)
      (intersection '("only" "not" "hardly" "hardly any" "scarcely" "never")
		    (append (words-in (place-below np 'adverb))
			    (words-in (place-below np 'determiner 'adverb))
			    (words-in (place-below np 'np 'adverb))
			    (words-in (place-below np 'np 'determiner 'adverb))
			    (words-in (place-below np 'prep 'adverb))
			    (words-in np))
		    :test #'equalp)))

(defun topic-of (clause)
  "The absolute path of the phrase that is the topic, with its preposition, or nil if it cannot be said"
  (let* ((on (place-below clause 'topic 'on))
	 (role (and (consp (below clause 'topic))
		    (every #'(lambda (pair) (eq (car pair) 'on)) (below clause 'topic))
		    (below clause 'topic 'on)
		    (cleft-role on clause)))
	 (up (path-butlast on))
	 (phrase (cond ((and (eq (car (path-last on)) 'np) (below up 'prep)) up)
		       (t (or (prepositional-phrase-of on clause) on))))
	 (mood (below clause 'mood)))
    (and role
	 (not (inside on (place-below clause 'circumstances)))
	 ;; In a statement, or in a clause with that
	 (null (below clause 'scope))
	 (or (eq mood 'declarative)
	     (and (eq mood 'bound-nominal-declarative)
		  (equal (below clause 'binder 'lex) "that")
		  (not (eq (below clause 'binder 'gap) 'yes))))
	 (not (is-cleft clause))
	 (not (eq (below clause 'verb-fronted) 'yes))
	 (not (eq (below clause 'synt-roles 'object 'fronted) 'yes))
	 (is-said on)
	 (not (in-subject on clause))
	 (not (before-the-verb phrase clause))
	 (every #'(lambda (around)
		    (and (not (subsume 'existential (below around 'process-type)))	; There was a letter
			 (not (left-out-agent on around))
			 (or (path-equal around clause) (not (eq (below around 'quoted) 'yes)))))
		(clauses-around on clause))
	 (not (eq (below on 'quoted) 'yes))
	 (not (is-it on))
	 (not (needs-inversion phrase))
	 ;; *What does Peter know that to Sam, Ruth gave?
	 (null (taken-from clause 'scope 'cleft 'topic))
	 phrase)))

(defun topic-possible (path)
  "(control (topic-possible path))"
  (topic-of (leads-to '{^} path)))

(defun topic-phrase-of (path)
  "For (topic-phrase #(external topic-phrase-of))"
  (topic-of (leads-to (path-butlast path) nil)))

;; ------------------------------------------------------------
;; The grammar.  In one alt with clefts and tags: see cleft-topic-and-tag in clause.lisp.
;; ------------------------------------------------------------

;; For a simple clause, when its subject and the places of its adverbials are known
(def-alt topic
  (((control (not (has-topic path))))
   ((control (has-topic path))
    (alt topic-possible
      (((control (topic-possible path))
	(cset ((- topic topic-focus)))
	(topic-phrase #(external topic-phrase-of))
	(topic-phrase ((moved yes)))
	(topic-focus ((pattern (moved-here))
		      (moved-here {^2 topic-phrase})
		      (punctuation ((after ",")))))
	(pattern (dots front-adverbial-2 dots topic-focus dots start dots)))
       ;; Fail without trying another voice: see define-bk-class in gr-modular.lisp
       ((control (not (topic-possible path)))
	(topic-refused yes)
	(topic-refused none)))))))


;; ============================================================
(provide "topic")
;; ============================================================
