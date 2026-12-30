;;; -*- Mode:Lisp; Syntax:Common-Lisp; Package: -*-
;;; -----------------------------------------------------------------------
;;; File:         passive.lisp
;;; Description:  Passive of a verb with a preposition: The letter was looked at by Ruth.
;;; Author:       Michael Elhadad
;;; Created:      30 Dec 2026  SURGE 2.4 VERSION
;;; Modified:     30 Dec 2026: The places after-front-1 and after-front-2 in the patterns
;;; -----------------------------------------------------------------------
;;; FUF - a functional unification-based text generation system. (Ver. 5.4)
;;;
;;; Copyright (c) 1987-2027 by Michael Elhadad.
;;;
;;; Released under the MIT License. See the file LICENSE.
;;; -----------------------------------------------------------------------

;; ============================================================
;; PREPOSITIONAL PASSIVES
;; ============================================================
;; ((cat clause) (tense past)
;;  (proc ((type lexical) (lex "look") (voice passive)
;;         (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
;;  (lex-roles ((looker ((cat proper) (lex "Ruth")))
;;              (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter"))))))))
;;                                                                      The letter was looked at by Ruth.
;; The noun phrase in the prepositional phrase is the subject, and the preposition stays after the verb.  The phrase is
;; - the second participant, with (voice passive), or if focus leads to it or to its np
;; - the third one of a lexical process, if focus leads to it:         The letter was taken care of by Ruth.
;; - a role of circum or pred-modif, if focus leads to it and the verb has no other complement:
;;   (focus {^ circum location})                                       This bed was slept in by Ruth.
;;
;; The active is said if neither voice nor focus asks for this.  An input that cannot be said fails.
;; passive-phrase leads to the prepositional phrase.  It has (preposition-only yes): it is not said as a phrase.
;; preposition-after-verb leads to its preposition.

(in-package "FUG5")

(defun is-phrase (place)
  "Is there a prepositional phrase at this absolute path?  An adverbial can be without its cat."
  (let ((cat (below place 'cat)))
    (if cat (subsume 'pp cat) (consp (below place 'np)))))

(defun phrase-at (place)
  "The absolute path of the prepositional phrase at this absolute path, or of the one whose np is there, or nil"
  (let ((up (path-butlast place)))
    (cond ((is-phrase place) place)
	  ((and (eq (car (path-last place)) 'np) (is-phrase up)) up))))

(defun phrase-in (clause feature)
  "The absolute path of the prepositional phrase to which focus or controlled leads, or to whose np it leads, or nil"
  (and (below clause feature) (phrase-at (place-below clause feature))))

(defun phrase-asked (clause)
  "The phrase that the input names: with focus, or with controlled in an infinitive: The letter wants to be looked at."
  (or (phrase-in clause 'focus) (phrase-in clause 'controlled)))

(defun phrase-for-passive (clause)
  "The absolute path of the prepositional phrase whose noun phrase is the subject of this clause if it is passive"
  (let ((asked (phrase-asked clause))
	(second (place-below clause 'oblique 2))
	(third (place-below clause 'oblique 3))
	(fourth (place-below clause 'oblique 4)))
    (flet ((given (place) (not (member (gdp *input* place) '(nil none)))))
      (cond ((equal (below clause 'process 'lex) "be") nil)
	    ;; This bed was slept in by Ruth.   *This bed was read a letter in.
	    ((and asked
		  (or (inside asked (place-below clause 'circumstances))
		      (inside asked (place-below clause 'predicate-modifiers))))
	     (and (notany #'given (list second third fourth)) asked))
	    ;; The letter was taken care of by Ruth.
	    ((and asked (path-equal asked third) (given second))
	     (and (not (is-phrase second)) (subsume 'lexical (below clause 'process-type)) asked))
	    ((given second) (and (is-phrase second) second))
	    ;; Sam was spoken to by Ruth.
	    ((given third) (and (is-phrase third) third))
	    ;; This house was lived in by Ruth.
	    ((given fourth) (and (is-phrase fourth) fourth))))))

(defun asks-passive (path)
  "Does the input ask for the passive of a prepositional phrase?   (control (asks-passive path))"
  (let* ((clause (leads-to '{^} path)) (phrase (phrase-for-passive clause)) (asked (phrase-asked clause)))
    (and phrase
	 (or (eq (below clause 'process 'voice) 'passive)
	     (and asked (path-equal phrase asked))))))

(defun third-in-passive (path)
  "The letter was taken care of by Ruth.   (control (third-in-passive path))"
  (let ((clause (leads-to '{^} path)))
    (and (below clause 'oblique 2)
	 (path-equal (phrase-for-passive clause) (place-below clause 'oblique 3)))))

(defun particle-after-object (path)
  "(control (particle-after-object path))"
  (and (stringp #@{^ process particle})
       (or (subsume 'pronoun #@{^ oblique 2 cat}) (not (eq #@{^ process particle-position} 'front)))))

(defun passive-possible (path)
  "Can the noun phrase be the subject?  Not that of a conjunction, not an adverb (from here), and not if the input puts
   the phrase in a place:   *In this bed was slept in.   (control (passive-possible path))"
  (let* ((clause (leads-to '{^} path)) (phrase (phrase-for-passive clause)))
    (and phrase
	 (consp (below phrase 'np))
	 (not (below phrase 'complex))
	 (not (below phrase 'position))
	 (notany #'(lambda (type) (subsume type (below phrase 'np 'cat))) '(pp adv ap))
	 (notany #'(lambda (place) (path-equal phrase (leads-to (path-append clause (path-cdr place)) nil)))
		 (places 'header 'front 'middle 'end 'final)))))

(defun passive-phrase-of (path)
  "For (passive-phrase #(external passive-phrase-of))"
  (phrase-for-passive (leads-to (path-butlast path) nil)))

(defun preposition-only (place)
  "Is only the preposition of the phrase at this absolute path said, because its noun phrase is the subject?
   Before its clause is unified, the input says it: It was the letter that Peter knows was looked at."
  (or (eq (below place 'preposition-only) 'yes)
      (and (> (path-len place) 2) (role-of-passive place))))

(defun is-passive-phrase (role path)
  "Is this role of circum or pred-modif the phrase whose noun phrase is the subject?
   (control (is-passive-phrase '{^ circum location} path))"
  (preposition-only (leads-to role path)))

(defun said-part (place)
  "What is said of a constituent: the subject, if it is the phrase of a passive"
  (if (preposition-only place) (place-below place 'np) place))

(defun focus-on-passive-phrase (path)
  "(control (focus-on-passive-phrase path))"
  (preposition-only (leads-to '{^ focus} path)))

(defun focus-not-subject (path)
  "Is the focus the noun phrase of a prepositional phrase that is not that of a passive?  It cannot be the subject.
   (control (focus-not-subject path))"
  (let ((phrase (phrase-in (leads-to '{^} path) 'focus)))
    (and phrase (not (preposition-only phrase)))))

(defun controls-passive-phrase (path)
  "The letter wants to be looked at, with (controlled {^ lex-roles target})
   (control (controls-passive-phrase path))"
  (and #@{^ controlled} (preposition-only (leads-to '{^ controlled} path))))

(defun passive-without-subject (path)
  "Has a verb in the passive only one participant?  *Ruth was slept.   Not of an event without an agent: The letter was
   opened, with (agentive no)   (control (passive-without-subject path))"
  (let* ((clause (leads-to '{^} path)) (type (below clause 'process-type)))
    (and (eq (below clause 'process 'voice) 'passive)
	 (below clause 'oblique 1)
	 (notany #'(lambda (n) (below clause 'oblique n)) '(2 3 4))
	 (or (subsume 'mental type)
	     (subsume 'verbal type)
	     (subsume 'lexical type)
	     (and (subsume 'material type) (eq (below clause 'process 'agentive) 'yes))))))

;; A phrase with a pronoun or an adverb of its own (where, to whom) does not have it if its noun phrase is the subject:
;; What was slept in by Ruth?   Who was spoken to?   The bed that was slept in.
;; These functions are for a feature of the role; they are called before the voice is known.

(defun only-second (role clause)
  "Is this participant the only one of its clause that can be the subject of a passive?   Not the location in:
   The box was pushed to the left."
  (every #'(lambda (pair)
	     (or (member (car pair) '(fset agent processor sayer carrier located identified possessor attribute))
		 (member (gdp *input* (path-extend (place-below clause 'participants) (car pair))) '(nil none))
		 (path-equal (place-below clause 'participants (car pair)) role)))
	 (below clause 'participants)))

(defun role-of-passive (role)
  "Is the role at this absolute path the phrase of a passive, as far as the input says it?"
  (let* ((role (leads-to role nil)) (clause (path-butlast role 2)) (asked (phrase-asked clause)))
    (or (and asked (path-equal asked role))
	(and (eq (below clause 'process 'voice) 'passive)
	     (is-phrase role)
	     (not (equal (below clause 'process 'lex) "be"))
	     (or (and (inside role (place-below clause 'participants))
		      (not (member (car (path-last role)) '(agent processor sayer carrier located identified possessor)))
		      (only-second role clause))
		 (and (inside role (place-below clause 'lexical-roles))
		      (path-equal role (place-below clause 'process 'subcat 2))))))))

(defun yes-in-active (path)
  "For (question-embedded #(external yes-in-active))"
  (if (role-of-passive (path-butlast path)) nil 'yes))

(defmacro def-word-in-active (name word)
  "For (question-pronoun ((lex #(external name)))): the word, or nothing in the passive"
  `(defun ,name (path)
     (if (role-of-passive (path-butlast path 2)) nil ,word)))

(def-word-in-active whom-in-active "whom")
(def-word-in-active where-in-active "where")
(def-word-in-active when-in-active "when")
(def-word-in-active how-in-active "how")
(def-word-in-active why-in-active "why")
(def-word-in-active how-far-in-active "how far")
(def-word-in-active how-long-in-active "how long")
(def-word-in-active how-often-in-active "how often")

(defmacro def-function-in-active (name function)
  "For (synt-funct #(external name)) in an adverbial: its function, or subject"
  `(defun ,name (path)
     (if (preposition-only (path-butlast path)) 'subject ',function)))

(def-function-in-active pred-adjunct-in-active pred-adjunct)
(def-function-in-active sent-adjunct-in-active sent-adjunct)
(def-function-in-active disjunct-in-active disjunct)

(defun attributive-voice (path)
  "For (voice #(external attributive-voice)): active, but not for This house was lived in by Ruth."
  (let ((clause (path-butlast path 2)))
    (if (and (stringp (below clause 'process 'lex))
	     (role-of-passive (path-append clause '{participants location})))
	nil
      'active)))

;; ------------------------------------------------------------
;; The grammar
;; ------------------------------------------------------------

;; A branch of voice, also for a passive that no participant can be the subject of
(def-alt prepositional-passive
  (((control (passive-possible path))
    (process ((voice passive)
	      (copula no)))
    (cset ((- passive-phrase {^ synt-roles obj-comp} {^ synt-roles iobject} {^ synt-roles dative})))
    (:! clause-level-at-1)
    (passive-phrase #(external passive-phrase-of))
    (passive-phrase
     ((preposition-only yes)
      ;; A question or a relative clause is about the subject: What was looked at by Ruth?
      (question-embedded no)
      (relative-embedded no)
      (realization {^2 synt-roles subject})
      (clause-level ((scoped {^3 scoped})
		     (embedded {^3 embedded})))
      ;; as in cat pp
      (np ((alt passive-np
	     (((cat #(under clause))
	       (mood ((alt (given present-participle)))))
	      ((cat ((alt (given np)))))))))))
    (synt-roles ((subject {^2 passive-phrase np})))
    ;; Last: a question of a clause above waits for this.   What does Peter know was looked at?
    (passive-phrase ((synt-funct subject)))
    (preposition-after-verb {^ passive-phrase prep})
    (preposition-after-verb ((cat prep)
			     (lex any)))
    ;; The patterns start like the one of the clause.  With (dots process ...) other orders are tried first, and a
    ;; clause around this one takes ten times as long.
    (alt preposition-place
      (;; The letter was taken care of by Ruth.
       ((control (third-in-passive path))
	(synt-roles ((fset (subject object by-obj))
		     (object {^2 oblique 2})))
	(alt particle-after-object
	  (;; Sam was taken it out on by Ruth.
	   ((control (particle-after-object path))
	    (pattern (dots stop-header dots front-adverbial-1 after-front-1 front-adverbial-2 after-front-2 dots start {^ synt-roles subject}
		      dots process dots {^ synt-roles object} particle preposition-after-verb dots stop-kernel dots)))
	   ((control (not (particle-after-object path)))
	    (pattern (dots stop-header dots front-adverbial-1 after-front-1 front-adverbial-2 after-front-2 dots start {^ synt-roles subject}
		      dots process dots {^ synt-roles object} preposition-after-verb dots stop-kernel dots))))))
       ;; The letter was put up with by Ruth.
       ((control (and (not (third-in-passive path)) (stringp #@{^ process particle})))
	(:! after-the-preposition)
	(pattern (dots stop-header dots front-adverbial-1 after-front-1 front-adverbial-2 after-front-2 dots start {^ synt-roles subject}
		      dots process particle preposition-after-verb dots stop-kernel dots)))
       ((control (not (or (third-in-passive path) (stringp #@{^ process particle}))))
	(:! after-the-preposition)
	(pattern (dots stop-header dots front-adverbial-1 after-front-1 front-adverbial-2 after-front-2 dots start {^ synt-roles subject}
		      dots process preposition-after-verb dots stop-kernel dots))))))
   ;; Fail without trying more: see define-bk-class in gr-modular.lisp
   ((control (not (passive-possible path)))
    (passive-refused yes)
    (passive-refused none))))

;; The other complement
(def-alt after-the-preposition
  (;; Sam was talked to about the letter by Ruth.
   ((control (and (consp #@{^ oblique 3}) (consp #@{^ oblique 2})))
    (synt-roles ((fset (subject object by-obj))
		 (object {^2 oblique 3}))))
   ((control (and (consp #@{^ oblique 4}) (consp #@{^ oblique 2})))
    (synt-roles ((fset (subject subj-comp by-obj))
		 (subj-comp {^2 oblique 4}))))
   ((control (not (and (consp #@{^ oblique 2}) (or (consp #@{^ oblique 3}) (consp #@{^ oblique 4})))))
    (synt-roles ((fset (subject by-obj)))))))


;; ============================================================
(provide "passive")
;; ============================================================
