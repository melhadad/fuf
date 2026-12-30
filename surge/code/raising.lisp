;;; -*- Mode:Lisp; Syntax:Common-Lisp; Package: -*-
;;; -----------------------------------------------------------------------
;;; File:         raising.lisp
;;; Description:  Raising verbs: There seems to be a problem.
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
;; RAISING VERBS
;; ============================================================
;; ((cat clause) (tense past) (raising ((lex "seem")))
;;  (proc ((type existential)))
;;  (partic ((located ((cat common) (definite no) (lex "problem"))))))      There seemed to be a problem.
;;
;; The clause keeps its process and its participants.  Its other features describe the finite verb, which is the raising
;; verb: tense, polarity, modality, mood, tag, adverb.
;;
;; raising      a verb:       (lex "seem")                                  Ruth seems to sleep.
;;              with a particle: (lex "turn") (particle "out")              There turned out to be a problem.
;;              passive:      (lex "say") (voice passive)                   There is said to be a problem.
;;              an adjective: (cat adj) (lex "likely")                      There's likely to be a problem.
;;              a phrase:     (cat ap) (lex "likely") (comparative yes)     Ruth is more likely to sleep.
;; complement   the second verb, in raising:
;;              mood          to-infinitive, the default, or present-participle:  It stopped raining.
;;              tense         (tense past): Ruth seems to have slept.  (tense present-progressive): to be sleeping
;;              polarity      (polarity negative): Ruth seems not to sleep.
;;
;; In the verb group event is the raising verb, or be before an adjective.  raising-word (the particle or the adjective)
;; and raised-verb, a verb group for the process, are after it: see verb-group.lisp.
;; An input that cannot be said as it is given fails (see raising-kind).

(in-package "FUG5")

(defun raised-ing (clause)
  "Is the second verb a participle?   It stopped raining."
  (eq (below clause 'raising 'complement 'mood) 'present-participle))

(defun tense-of-raised (tense)
  "The tense of an infinitive that says this tense, or nil:  slept: to have slept   was sleeping: to have been sleeping"
  (flet ((is (&rest names) (some #'(lambda (name) (subsume name tense)) names)))
    (cond ((or (null tense) (is 'present)) 'present)
	  ((is 'past 'present-perfect 'past-perfect) 'present-perfect)
	  ((is 'present-progressive) 'present-progressive)
	  ((is 'past-progressive 'tense-16 'tense-17) 'tense-17)
	  ((is 'tense-11) 'tense-11))))		; is going to sleep: to be going to sleep

(defun complement-possible (clause)
  "Can the complement in raising be said?   *There seems to will be a problem.   *It stopped having rained."
  (let* ((complement (place-below clause 'raising 'complement))
	 (value (gdp *input* complement)))
    (or (member value '(nil none))
	(and (consp value)
	     (every #'(lambda (pair) (member (car pair) '(mood tense polarity))) value)
	     (member (below complement 'mood) '(nil infinitive to-infinitive present-participle))
	     (member (below complement 'polarity) '(nil positive negative))
	     (if (raised-ing clause)
		 (eq (tense-of-raised (below complement 'tense)) 'present)
	       (tense-of-raised (below complement 'tense)))))))

(defun raising-kind (clause)
  "What raises the subject in the clause at this absolute path?   nil if nothing does; verb, adjective;
   refused if it cannot be said as it is given"
  (let* ((raising (place-below clause 'raising))
	 (value (gdp *input* raising))
	 (cat (below raising 'cat)))
    (flet ((only (&rest features)
	     (every #'(lambda (pair) (member (car pair) features)) value))
	   (word (place) (stringp (below place 'lex))))
      (cond ((member value '(nil none)) nil)
	    ((or (not (consp value))
		 (not (complement-possible clause))
		 (member (below clause 'mood) '(past-participle verbless))
		 (eq (below clause 'verb-fronted) 'yes)
		 (below clause 'process 'complex) ; one second verb
		 ;; Nothing stands for the verb: *Peter stopped, for: stopped sleeping   But: So did Peter.
		 (and (eq (below clause 'verb-phrase-ellipsis) 'yes) (raised-ing clause) (not (so-word clause)))
		 ;; *The more Ruth is more likely to sleep
		 (and (is-correlated clause) (subsume 'yes (below raising 'comparative))))
	     'refused)
	    ((member cat '(nil verb))
	     (if (and (word raising)
		      (only 'cat 'lex 'voice 'particle 'complement)
		      (member (below raising 'voice) '(nil active passive))
		      (or (null (below raising 'particle)) (stringp (below raising 'particle))))
		 'verb
	       'refused))
	    ((eq cat 'adj)
	     (if (and (word raising) (only 'cat 'lex 'complement)) 'adjective 'refused))
	    ((subsume 'ap cat)
	     (if (and (or (word raising) (below raising 'complex))
		      (null (below raising 'voice))
		      (null (below raising 'particle)))
		 'adjective
	       'refused))
	    (t 'refused)))))

(defun has-raising (path)
  "(control (has-raising path))"
  (raising-kind (leads-to '{^} path)))

(defun keeps-raising (path)
  "Is the raising verb said, although the verb phrase is left out?   Peter seems to.   But: So does Peter.
   (control (keeps-raising path))"
  (let ((clause (leads-to '{^} path)))
    (and (raising-kind clause) (not (so-word clause)))))

(defun finite-verb-word (clause)
  "The main verb after the auxiliaries: that of the process, the raising verb, or be before an adjective"
  (case (raising-kind clause)
    (verb (below clause 'raising 'lex))
    (adjective "be")
    (t (below clause 'process 'lex))))

(defun finite-verb-voice (clause)
  (case (raising-kind clause)
    (verb (or (below clause 'raising 'voice) 'active))
    (adjective 'active)
    (t (below clause 'process 'voice))))

(defun same-raising (clause1 clause2)
  "Do two clauses have the same raising verb, or both none?   Ruth seems to open the letter and Peter the door."
  (labels ((value (clause) (below clause 'raising))
	   (same (value1 value2)
	     (cond ((and (consp value1) (consp value2))
		    (flet ((inside (pairs others)
			     (every #'(lambda (pair) (same (second pair) (second (assoc (first pair) others)))) pairs)))
		      (and (inside value1 value2) (inside value2 value1))))
		   (t (equal value1 value2)))))
    (same (value clause1) (value clause2))))

;; ------------------------------------------------------------
;; The grammar.  In one alt with clefts and topics: see cleft-topic-inversion-parenthetical-and-tag in clause.lisp.
;; ------------------------------------------------------------

;; For a verb group: what its main verb is.  Functions and not an alt, which would lengthen the search in every clause.
;; They return the place of the value, which can still come: (event ((lex #(external event-lex))))
(defun raising-of-event (path)
  "Two values, for a feature of the verb group at this path: the absolute path of the verb group, and verb, adjective or
   nil: what raises the subject in its clause"
  (let ((verb (leads-to path nil)))
    (values verb
	    (and (consp (below verb 'raising))
		 (if (member (below verb 'raising 'cat) '(nil verb)) 'verb 'adjective)))))

(defun event-lex (path)
  (multiple-value-bind (verb raising) (raising-of-event (path-butlast path 2))
    (case raising
      (verb (place-below verb 'raising 'lex))	; There seems to be a problem.
      (adjective "be")				; There's likely to be a problem.
      (t (place-below verb 'lex)))))

(defun event-voice (path)
  (multiple-value-bind (verb raising) (raising-of-event (path-butlast path))
    (case raising
      (verb (or (below verb 'raising 'voice) 'active)) ; There is said to be a problem.
      (adjective 'active)
      (t (place-below verb 'voice)))))

(defun event-copula (path)
  (multiple-value-bind (verb raising) (raising-of-event (path-butlast path))
    (if raising 'no (place-below verb 'copula))))

(defun has-raised-verb (path)
  "For a control in the verb group, which has the feature raising of its clause   (control (has-raised-verb path))"
  (consp (below (leads-to '{^} path) 'raising)))

(defun raised-tense (path)
  "For (raised-verb ((tense #(external raised-tense))))"
  (tense-of-raised (below (leads-to (path-butlast path 2) nil) 'raising 'complement 'tense)))

;; For the process of a clause with raising: what follows the main verb.  The clause gives it: an alt for it in every
;; verb group would lengthen the search.
(def-conj raised-verb
  (alt raising-word
    (;; There turned out to be a problem.
     ((control (stringp #@{^ raising particle}))
      (raising-word ((cat adv) (lex {^2 raising particle}))))
     ;; There's likely to be a problem.   Ruth is more likely to sleep.
     ((control (not (member #@{^ raising cat} '(nil verb))))
      (raising-word {^ raising}))
     ((control (and (not (stringp #@{^ raising particle})) (member #@{^ raising cat} '(nil verb))))
      (raising-word none))))
  (raised-verb ((cat verb-group)
		(raising none)
		(lex {^2 lex})
		(voice {^2 voice})
		(copula {^2 copula})
		(internal-adverb {^2 internal-adverb})
		(tense #(external raised-tense))
		(polarity {^2 raising complement polarity})
		(epistemic-modality none)
		(deontic-modality none)
		(interrogative none)
		(adverb none)
		(parenthetical none)))
  (alt raised-ending
    (((control (eq #@{^ raising complement mood} 'present-participle))
      (raised-verb ((ending present-participle))))
     ((control (not (eq #@{^ raising complement mood} 'present-participle)))
      (raised-verb ((ending infinitive))))))
  (alt raising-left-out (:index verb-phrase-ellipsis)
    (((verb-phrase-ellipsis no)
      (pattern (dots event dots raising-word raised-verb)))
     ;; So does Peter: only the auxiliary is said.
     ((verb-phrase-ellipsis #(under yes))))))

;; For a simple clause
(def-alt raising
  (((control (not (has-raising path))))
   ((control (not (member (has-raising path) '(nil refused))))
    (process ((:& raised-verb))))
   ;; Fail without trying another voice: see define-bk-class in gr-modular.lisp
   ((control (eq (has-raising path) 'refused))
    (raising-refused yes)
    (raising-refused none))))


;; ============================================================
(provide "raising")
;; ============================================================
