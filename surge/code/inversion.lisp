;;; -*- Mode:Lisp; Syntax:Common-Lisp; Package: -*-
;;; -----------------------------------------------------------------------
;;; File:         inversion.lisp
;;; Description:  Inversion: On the table was a letter.  Only on Monday did Ruth sleep.  So did Peter.
;;; Author:       Michael Elhadad
;;; Created:      29 Dec 2026  SURGE 2.4 VERSION
;;; Modified:     30 Dec 2026: Never does Ruth have to open the letter
;;;                            So was this bed, for: slept in
;;;                            after-so, after-subject: So, however, did Peter.
;;; -----------------------------------------------------------------------
;;; FUF - a functional unification-based text generation system. (Ver. 5.4)
;;;
;;; Copyright (c) 1987-2027 by Michael Elhadad.
;;;
;;; Released under the MIT License. See the file LICENSE.
;;; -----------------------------------------------------------------------

;; ============================================================
;; INVERSION
;; ============================================================
;; In statements and in clauses with that.  (In questions see mood.lisp, for: said Ruth see verb-fronted in clause.lisp.)
;;
;; place      The whole verb group is before the subject, after a place that is in front.  The input asks for it:
;;            (inversion yes) (topic ((on {^2 partic location})))             On the table was a letter.
;;            (inversion yes) (front-adverbial-1 {^ circum location})         In the garden stood a nurse.
;; auxiliary  The auxiliary is before the subject, after a phrase in front that is negative or has only.  The
;;            grammar does it by itself; (inversion no) prevents it for an adverbial.
;;            (topic ((on {^2 partic affected}))) (focusing-1 ((lex "only") (on {^2 partic affected})))
;;                                                                            Only this letter did Ruth open.
;;            (front-adverbial-1 ((cat adv) (lex "never")))                   Never has Ruth opened this letter.
;; so         With (verb-phrase-ellipsis yes) and (focusing-1 ((lex "so") (on {^2 partic agent}))):
;;                                                                            So did Peter.
;;            and in a negative clause                                        Neither did Peter.
;;
;; The phrase stands next to the verb and has no comma:  However, on the table was a letter.
;; An input that cannot be said as it is given fails (refused in clause-inversion).

(in-package "FUG5")

;; ------------------------------------------------------------
;; The phrases
;; ------------------------------------------------------------

(defun statement-or-that (clause)
  "Is it a statement, or a clause with that?   Ruth slept.   Peter knows that Ruth slept."
  (and (null (below clause 'scope))
       (or (eq (below clause 'mood) 'declarative)
	   (and (eq (below clause 'mood) 'bound-nominal-declarative)
		(equal (below clause 'binder 'lex) "that")
		(not (eq (below clause 'binder 'gap) 'yes))))))

(defparameter *inverting-words*
  '("only" "not" "never" "hardly" "hardly any" "hardly ever" "scarcely" "scarcely any" "scarcely ever" "barely"
    "rarely" "seldom" "nowhere" "no longer" "not once" "not often" "not only" "at no time" "under no circumstances"
    "in no way" "on no account")
  "Never has Ruth slept.   Not: no doubt, not surprisingly, not long ago")

(defun needs-inversion (phrase)
  "Must the subject and the verb be inverted after this phrase?   Nothing did Ruth open.   At no time did Ruth sleep.
   With only in focusing-1 see only-on."
  (or (negative-np phrase t)
      (intersection *inverting-words*
		    (append (words-in phrase)
			    (words-in (place-below phrase 'adverb))
			    (words-in (place-below phrase 'determiner 'adverb))
			    (words-in (place-below phrase 'np 'adverb))
			    (words-in (place-below phrase 'np 'determiner 'adverb))
			    (words-in (place-below phrase 'prep 'adverb)))
		    :test #'equalp)))

(defun not-the-clause (phrase clause)
  "Is only the phrase negative, and not the clause?   With no key, Ruth slept.   For no reason, Ruth slept.
   In no time, Ruth opened the letter."
  (or (member (below phrase 'prep 'lex) '("with" "without") :test #'equalp)
      (and (equalp (below phrase 'prep 'lex) "in")
	   (equalp (below phrase 'np 'lex) "time"))
      (some #'(lambda (role) (path-equal phrase (place-below clause 'circumstances role)))
	    '(accompaniment co-event reason concession contrast exception substitution addition result))))

(defun only-on (phrase clause)
  "Does only in focusing-1, -2 or -3 stand before this phrase?   Only on Monday did Ruth sleep."
  (some #'(lambda (name)
	    (and (equalp (below clause name 'lex) "only")
		 (below clause name 'on)
		 (let ((focus (focusing-phrase (place-below clause name 'on) clause)))
		   (and focus (path-equal focus phrase)))))
	'(focusing-1 focusing-2 focusing-3)))

(defun inverts (phrase clause &optional topic)
  "Is there inversion after this phrase in front of the clause?"
  (or (only-on phrase clause)
      (and (needs-inversion phrase)
	   (or topic (not (not-the-clause phrase clause))))))

(defun adverbials-in-front (clause)
  "The absolute paths of what is in front-adverbial-1 and front-adverbial-2"
  (loop for place in (places 'front)
	for name = (car (path-last place))
	when (below clause name) collect (place-below clause name)))

(defun place-phrase (phrase clause)
  "Is this phrase in front a place?   on the table, here, into the garden   One that the input gives in
   front-adverbial-1 itself has no role: it is taken for a place, but not a relater (however)."
  (flet ((in (group &rest roles)
	   (some #'(lambda (role)
		     (let ((place (place-below clause group role)))
		       (and (or (below clause group role))
			    (or (path-equal phrase place)
				(path-equal phrase (or (prepositional-phrase-of place clause) place))))))
		 roles)))
    (or (some #'(lambda (place) (path-equal phrase (path-append clause (path-cdr place)))) (places 'front))
	(in 'participants 'location)
	(in 'predicate-modifiers 'location 'origin 'destination 'direction 'path)
	(in 'circumstances 'location 'location2 'origin))))

(defun so-word (clause)
  "The focusing adverb so, neither or nor of the clause: its name, or nil"
  (find-if #'(lambda (name) (eq (focusing-type (or (below clause name 'lex) "")) 'so))
	   '(focusing-1 focusing-2 focusing-3)))

;; ------------------------------------------------------------
;; What kind of inversion?
;; ------------------------------------------------------------

(defun can-be-inverted (clause)
  (and (statement-or-that clause)
       (not (eq (below clause 'verb-fronted) 'yes))
       (not (eq (below clause 'synt-roles 'object 'fronted) 'yes))
       ;; *What does Peter know that never has Ruth opened?
       (null (taken-from clause 'scope 'cleft 'topic))))

(defun auxiliary-possible (clause)
  "Can one word be put before the subject?   Only this letter does Ruth not have to open.   Neither had Peter.
   Not where not would come between had and better: *Only this letter had Ruth not better open."
  (let ((verb (path-append clause '{process})))
    (and (can-be-inverted clause)
	 (or (so-word clause)
	     (not (several-words (modal-of verb)))
	     (not (subsume 'negative (below verb 'polarity)))
	     (not-inside-modal verb)))))

(defun place-possible (phrase clause)
  "Can the verb group stand between this phrase, the last one in front, and the subject?   Only be, and verbs without
   an object.   *On the table was it.   *On the table wasn't a letter.   *On the table was a letter, wasn't it?"
  (let ((subject (place-below clause 'synt-roles 'subject)))
    (and phrase
	 (place-phrase phrase clause)
	 (can-be-inverted clause)
	 (is-said subject)
	 (notany #'(lambda (type) (subsume type (below subject 'cat))) '(personal-pronoun clause))
	 (not (eq (below subject 'cat) 'pronoun))
	 (notany #'(lambda (role) (consp (below clause 'synt-roles role))) '(object iobject obj-comp dative by-obj))
	 (or (null (below clause 'synt-roles 'subj-comp))
	     (path-equal phrase (place-below clause 'synt-roles 'subj-comp)))
	 (not (subsume 'existential (below clause 'process-type)))
	 (member (below clause 'tag) '(nil no))
	 (not (eq (below clause 'verb-phrase-ellipsis) 'yes))
	 (not (subsume 'negative (below clause 'polarity)))
	 (not (subsume 'negative (below clause 'process 'polarity)))
	 (notany #'(lambda (slot) (member "never" (words-in (place-below clause slot)) :test #'equalp))
		 '(adverb pre-adverb internal-adverb)))))

(defun so-possible (clause)
  "So did Peter.   Neither did Peter.   Nor did Peter."
  (let ((name (so-word clause)))
    (and (auxiliary-possible clause)
	 (not (is-topicalized clause))
	 (eq (below clause 'verb-phrase-ellipsis) 'yes)
	 (below clause name 'on)
	 (path-equal (said-part (place-below clause name 'on)) (place-below clause 'synt-roles 'subject))
	 (notany #'(lambda (phrase) (inverts phrase clause)) (adverbials-in-front clause))
	 (or (equalp (below clause name 'lex) "so")
	     (subsume 'negative (below clause 'polarity))))))

(defun clause-inversion (clause)
  "What is inverted in the clause at this absolute path?   nil if nothing is; place, auxiliary, so (see above);
   refused if it cannot be said as it is given"
  (let* ((clause (leads-to clause nil))
	 (asked (below clause 'inversion))
	 (topic (and (is-topicalized clause) (topic-of clause)))
	 (adverbials (adverbials-in-front clause))
	 (last (or topic (car (last adverbials)))))
    (flet ((inverting (phrase) (inverts phrase clause (eq phrase topic))))
      (cond ((not (member asked '(nil no yes))) 'refused)
	    ;; *Never it was Ruth who opened the letter.
	    ((is-cleft clause)
	     (if (or (eq asked 'yes)
		     (so-word clause)
		     (and (not (eq asked 'no)) (some #'inverting adverbials)))
		 'refused
	       nil))
	    ((so-word clause) (if (and (not (eq asked 'no)) (so-possible clause)) 'so 'refused))
	    ((eq asked 'no) nil)
	    ((and (eq asked 'yes) (place-possible last clause)
		  (notany #'inverting (remove last (append adverbials (and topic (list topic))))))
	     'place)
	    ((and last (some #'inverting (append adverbials (and topic (list topic)))))
	     (cond ((not (subsume 'finite (below clause 'mood))) ; Never open the letter.
		    (if (eq asked 'yes) 'refused nil))
		   ;; It must be the last one: *At no time, on Monday, did Ruth sleep.
		   ((and (auxiliary-possible clause)
			 (inverting last)
			 ;; *Only Ruth slept does Peter know.   But: only that Ruth slept
			 (not (and (subsume 'clause (below last 'cat)) (equal (below last 'binder 'lex) "")))
			 (notany #'inverting (remove last (append adverbials (and topic (list topic))))))
		    'auxiliary)
		   (t 'refused)))
	    ((eq asked 'yes) 'refused)))))

(defun inversion-kind (path)
  "(control (eq (inversion-kind path) 'place))"
  (clause-inversion (leads-to '{^} path)))

(defun conjunction-inverts (path)
  "Is a phrase that needs inversion in front of a conjunction of clauses?  *At no time, Ruth slept and Peter sang.
   (control (not (conjunction-inverts path)))"
  (let ((clause (leads-to '{^} path)))
    (some #'(lambda (phrase) (inverts phrase clause)) (adverbials-in-front clause))))

(defun inversion-in-front (path role)
  "Do the other adverbials go to the end, because of an inversion?  And does this role, because it would cause one
   which the input does not ask for?   Ruth slept at no time.   (control (inversion-in-front path '{^ circum time}))"
  (let ((clause (leads-to '{^} path)))
    (or (eq (below clause 'inversion) 'yes)
	(some #'(lambda (phrase) (inverts phrase clause)) (adverbials-in-front clause))
	(inverts (leads-to role path) clause))))

(defun comma-in-front (path)
  "Is there a comma after this adverbial in front?   On Monday, Ruth slept.   Only on Monday did Ruth sleep.
   For the control in a role of circum"
  (let* ((phrase (leads-to '{^} path))
	 (clause (leads-to (path-butlast path 3) nil))
	 (asked (below clause 'inversion)))
    (or (eq asked 'no)
	(not (or (and (eq asked 'yes) (place-phrase phrase clause))
		 (and (inverts phrase clause) (statement-or-that clause)))))))

(defun negative-in-front (clause)
  "Is the clause negative because of what is in front?   At no time did Ruth sleep, did she?   Not: only on Monday"
  (and (eq (clause-inversion clause) 'auxiliary)
       (some #'(lambda (phrase)
		 (and (needs-inversion phrase)
		      (not (only-on phrase clause))
		      (not (member "only" (append (words-in (place-below phrase 'adverb))
						  (words-in (place-below phrase 'prep 'adverb))
						  (words-in (place-below phrase 'np 'adverb)))
				   :test #'equalp))))
	     (adverbials-in-front clause))))

;; ------------------------------------------------------------
;; The grammar.  In one alt with clefts, topics and tags: see clause.lisp.
;; ------------------------------------------------------------

(def-alt inversion
  (((control (not (inversion-kind path))))
   ((control (inversion-kind path))
    (alt inversion-kind
      (;; On the table was a letter.
       ((control (eq (inversion-kind path) 'place))
	(cset ((- subject-after)))
	(synt-roles ((subject ((moved yes)))))
	(subject-after ((pattern (moved-here))
			(moved-here {^2 synt-roles subject})))
	(process ((formality formal)))		; not: On the table's a letter.
	(pattern (dots start dots process dots particle dots subject-after dots stop-kernel dots)))
       ;; Only this letter did Ruth open.   Only this letter did Ruth not open.
       ((control (eq (inversion-kind path) 'auxiliary))
	(:& inverted-auxiliary)
	(pattern (dots front-adverbial-2 dots topic-focus dots fronted-aux start dots
		       {^ synt-roles subject} after-subject fronted-not dots process dots)))
       ;; So did Peter.   Neither did Peter: not is not said.
       ((control (eq (inversion-kind path) 'so))
	(:& inverted-auxiliary)
	(pattern (dots front-adverbial-2 dots focusing-in-front after-so fronted-aux start dots)))
       ;; Fail without trying another voice: see define-bk-class in gr-modular.lisp
       ((control (eq (inversion-kind path) 'refused))
	(inversion-refused yes)
	(inversion-refused none)))))))

;; The verb group is that of the question: Did Ruth open this letter?
(def-conj inverted-auxiliary
  (process ((interrogative yes-no)))
  (fronted-aux ((formality formal)))		; not: Only this letter's Ruth opened.
  (:& auxiliary-in-front))


;; ============================================================
(provide "inversion")
;; ============================================================
