;;; -*- Mode:Lisp; Syntax:Common-Lisp; Package: -*-
;;; -----------------------------------------------------------------------
;;; File:         parenthetical.lisp
;;; Description:  Words between commas inside the clause: Ruth, however, slept.
;;; Author:       Michael Elhadad
;;; Created:      30 Dec 2026  SURGE 2.4 VERSION
;;; Modified:     30 Dec 2026: Ruth is, however, likely to sleep (raising.lisp)
;;; -----------------------------------------------------------------------
;;; FUF - a functional unification-based text generation system. (Ver. 5.4)
;;;
;;; Copyright (c) 1987-2027 by Michael Elhadad.
;;;
;;; Released under the MIT License. See the file LICENSE.
;;; -----------------------------------------------------------------------

;; ============================================================
;; PARENTHETICALS
;; ============================================================
;; ((cat clause) (tense past) (proc ((type material) (effective no) (lex "sleep")))
;;  (partic ((agent ((cat proper) (lex "Ruth")))))
;;  (relaters ((time ((cat adv) (lex "however") (position middle))))))            Ruth, however, slept.
;;
;; position : front             However, Ruth slept.                 the default of time and cond
;;            middle            Ruth, of course, slept.              the default of comment
;;            after-auxiliary   Ruth has, however, slept.
;;            end               Ruth slept, however.
;; middle is after the first phrase of the clause:
;;     Ruth, however, slept.                  On Monday, however, Ruth slept.
;;     What, however, did Ruth open?          This letter, however, Ruth opened.
;;     Never, however, has Ruth slept.        It was Ruth, however, who slept.
;; but after the subject in:  Did Ruth, however, sleep?  that Ruth, however, slept;  who, however, slept
;; and after the auxiliary in:  There was, however, a letter.
;; after-auxiliary is after the subject if there is no auxiliary.
;;
;; In the relaters time, cond and comment (a word, a phrase, or a clause: Ruth, I think, slept).  middle and
;; after-auxiliary are also for a role of circum, the interjection and the addressee:  Ruth, on Monday, slept.
;; The commas are the default: (punctuation ((before "(") (after ")"))) gives  Ruth (however) slept.
;;
;; The places in the clause are after-front-1, after-front-2, after-topic, after-question, after-so,
;; after-cleft-focus, before-cleft-end, after-subject, and parenthetical in the verb group.  At the end it is
;; parenthetical-end.  Each has one constituent: an input with two for one place fails, like one with
;; middle in a command or in a conjunction of clauses, which have no place for it.

(in-package "FUG5")

(defun relater-position (role path)
  "Where is this relater?   front, middle, after-auxiliary, end, or refused
   (control (eq (relater-position 'time path) 'front))"
  (let* ((clause (leads-to '{^} path)) (position (below clause 'relaters role 'position)))
    (cond ((null position)
	   ;; Of course, open the letter.   Of course, Ruth slept and Peter left.
	   (if (and (eq role 'comment) (not (eq (below clause 'mood) 'imperative)) (not (below clause 'complex)))
	       'middle
	     'front))
	  ((member position '(front middle after-auxiliary end)) position)
	  (t 'refused))))

(defun inside-the-clause (clause)
  "What the input wants in the middle of the clause at this absolute path or after its auxiliary: a list of
   (position place).  An adverbial is not in it if the input gives it a place: (pre-adverb {^ circum time})"
  (let ((path (path-extend clause 'control)) (found nil))
    (flet ((add (position place)
	     (when (and (member position '(middle after-auxiliary))
			(not (find place found :key #'second :test #'path-equal)))
	       (push (list position place) found))))
      (dolist (role '(time cond comment))
	(when (below clause 'relaters role)
	  (add (relater-position role path) (place-below clause 'relaters role))))
      (dolist (pair (let ((circum (below clause 'circumstances))) (and (consp circum) circum)))
	(let ((place (place-below clause 'circumstances (car pair))))
	  (when (and (not (member (car pair) '(fset at-loc in-loc on-loc from-loc to-loc)))
		     (consp (gdp *input* place))
		     (not (eq (below place 'gap) 'yes))
		     (not (place-in-clause place path)))
	    (add (below place 'position) place))))
      (dolist (name '(interjection addressee))
	(when (below clause name)
	  (add (below clause name 'position) (place-below clause name)))))
    (nreverse found)))

(defun has-parenthetical (path)
  "(control (has-parenthetical path))"
  (and (inside-the-clause (leads-to '{^} path)) t))

(defun nothing-inside (path)
  "Is nothing wanted in the middle of this conjunction of clauses?   (control (nothing-inside path))"
  (let ((clause (leads-to '{^} path)))
    (and (null (inside-the-clause clause))
	 (notany #'(lambda (place) (below clause (car (path-last place)))) (places 'middle)))))

(defun after-front (clause)
  "after-front-1 or after-front-2: after the first adverbial in front, or nil.   On Monday, however, Ruth slept.
   Not after a relater:   However, Ruth, of course, slept."
  (loop for (name slot) in '((front-adverbial-1 after-front-1) (front-adverbial-2 after-front-2))
	when (and (below clause name)
		  (notany #'(lambda (role)
			      (and (below clause 'relaters role)
				   (path-equal (place-below clause name) (place-below clause 'relaters role))))
			  '(time cond comment)))
	  return slot))

(defun asks-subject (clause)
  "Who slept?"
  (and (below clause 'scope)
       (path-equal (place-below clause 'scope) (place-below clause 'synt-roles 'subject))))

(defun slot-of-middle (clause)
  "The place after the first phrase of the clause, or nil"
  (let ((mood (below clause 'mood)))
    (cond ((eq mood 'imperative) nil)
	  ((is-cleft clause) (if (wh-cleft clause) 'before-cleft-end 'after-cleft-focus))
	  ((after-front clause))
	  ((is-topicalized clause) 'after-topic)
	  ((eq (clause-inversion clause) 'so) 'after-so)
	  ((or (eq mood 'wh) (subsume 'wh-infinitive mood)) 'after-question)
	  ;; There was, however, a letter.
	  ((and (subsume 'existential (below clause 'process-type)) (not (subsume 'interrogative mood)))
	   (slot-after-auxiliary clause))
	  (t 'after-subject))))

(defun has-auxiliary (clause)
  "Is there an auxiliary before the main verb, or is the main verb be?   Ruth has, however, slept.
   Not if it has several words: Ruth, however, has to sleep.   Not be at the end of a relative clause."
  (let ((verb (place-below clause 'process)) (mood (below clause 'mood)))
    (labels ((given (&rest features) (or (apply #'below clause features) (apply #'below verb features)))
	     (negative () (subsume 'negative (given 'polarity))))
      (cond ((several-words (modal-of verb)) nil)
	    ;; Peter didn't, however.   But: Peter, however, did.
	    ((eq (given 'verb-phrase-ellipsis) 'yes) (negative))
	    ((equal (finite-verb-word clause) "be")
	     (or (not (or (eq (below clause 'generic-mood) 'relative) (subsume 'wh-nominal mood)))
		 (asks-subject clause)))
	    ((subsume 'non-finite mood)
	     (or (and (eq mood 'imperative) (or (negative) (eq (given 'insistence) 'yes)))
		 (and (not (eq mood 'imperative)) (not (member (given 'tense) '(nil present past))))))
	    (t (or (negative)
		   (eq (given 'insistence) 'yes)
		   (eq (finite-verb-voice clause) 'passive)
		   (not (member (given 'tense) '(nil present past)))
		   (not (member (given 'epistemic-modality) '(nil no)))
		   (not (member (given 'deontic-modality) '(nil no)))))))))

(defun slot-after-auxiliary (clause)
  "The place after the auxiliary: in the verb group, or after the subject; nil if there is none"
  (let ((mood (below clause 'mood)) (inversion (clause-inversion clause)))
    (cond ((eq inversion 'so) nil)
	  ((and (not (is-cleft clause))
		(or (eq mood 'yes-no) (eq inversion 'auxiliary) (and (eq mood 'wh) (not (asks-subject clause)))))
	   'after-subject)		; Has Ruth, however, slept?
	  ((has-auxiliary clause) 'parenthetical)
	  ((eq mood 'imperative) nil)	; *Open, however, the letter.
	  ((and (eq mood 'wh) (asks-subject clause)) 'after-question)
	  (t 'after-subject))))

(defun parenthetical-slots (clause)
  "A list of (slot place) for the clause at this absolute path, or refused"
  (let ((slots (mapcar #'(lambda (request)
			   (list (if (eq (first request) 'middle) (slot-of-middle clause) (slot-after-auxiliary clause))
				 (second request)))
		       (inside-the-clause clause))))
    (if (and (every #'first slots)
	     (= (length slots) (length (remove-duplicates slots :key #'first)))
	     ;; *It was, on Monday, that Ruth slept.
	     (notany #'(lambda (slot)
			 (and (is-cleft clause) (inside (place-below clause 'cleft 'on) (second slot))))
		     slots)
	     ;; A sentence ends after Oh!
	     (notany #'(lambda (slot) (and (eq (car (path-last (second slot))) 'interjection)
					   (eq (below (second slot) 'emphatic) 'yes)))
		     slots))
	slots
      'refused)))

(defun parentheticals-possible (path)
  "(control (parentheticals-possible path))"
  (consp (parenthetical-slots (leads-to '{^} path))))

(defun parenthetical-in (slot path)
  "What is in this place of the clause: an absolute path, or nil   (control (parenthetical-in 'after-subject path))"
  (second (assoc slot (parenthetical-slots (leads-to '{^} path)))))

;; ------------------------------------------------------------
;; The grammar
;; ------------------------------------------------------------

(def-conj between-commas
  (punctuation ((before ((alt (given ",")))) (after ((alt (given ",")))))))

;; For a relater or an interjection at the end.  They get their place at once, also in a conjunction of clauses:
;; Ruth slept and Peter left, however.
(defmacro def-at-the-end (name constituent)
  `(def-alt ,name
     (((control (free '{^ parenthetical-end} path))
       (parenthetical-end ,constituent)
       (parenthetical-end ((:& between-commas))))
      ((control (not (free '{^ parenthetical-end} path)))
       (parenthetical-refused yes)
       (parenthetical-refused none)))))

(def-at-the-end time-at-the-end {^ relaters time})
(def-at-the-end cond-at-the-end {^ relaters cond})
(def-at-the-end comment-at-the-end {^ relaters comment})
(def-at-the-end interjection-at-the-end {^ interjection})

;; For each place a function for #(external ...) and an alt.  All but after-subject are in the patterns of the clause.
(defmacro def-parenthetical-slot (slot &rest features)
  (let ((place (read-from-string (concatenate 'string "what-is-" (string slot)))))
    `(progn
       (defun ,place (path)
	 (second (assoc ',slot (parenthetical-slots (leads-to (path-butlast path ,(if (eq slot 'parenthetical) 2 1)) nil)))))
       (def-alt ,(read-from-string (concatenate 'string (string slot) "-slot"))
	 (((control (not (parenthetical-in ',slot path))))
	  ((control (parenthetical-in ',slot path))
	   ,@(if (eq slot 'parenthetical)
		 `((process ((parenthetical #(external ,place))))
		   (process ((parenthetical ((:& between-commas))))))
	       `((,slot #(external ,place))
		 (,slot ((:& between-commas)))))
	   ,@features))))))

(def-parenthetical-slot after-front-1)
(def-parenthetical-slot after-front-2)
(def-parenthetical-slot after-topic)
(def-parenthetical-slot after-question)
(def-parenthetical-slot after-so)
(def-parenthetical-slot after-cleft-focus)
(def-parenthetical-slot before-cleft-end)
(def-parenthetical-slot parenthetical)
(def-parenthetical-slot after-subject
  (pattern (dots start dots {^ synt-roles subject} after-subject dots stop-kernel dots)))

;; For a simple clause, when its subject and the places of its adverbials are known, after clefts, topics and inversion.
(def-alt parentheticals
  (((control (not (has-parenthetical path))))
   ((control (has-parenthetical path))
    (alt parentheticals-possible
      (((control (parentheticals-possible path))
	(:! after-front-1-slot)
	(:! after-front-2-slot)
	(:! after-topic-slot)
	(:! after-question-slot)
	(:! after-so-slot)
	(:! after-cleft-focus-slot)
	(:! before-cleft-end-slot)
	(:! parenthetical-slot)
	(:! after-subject-slot))
       ;; Fail without trying another voice: see define-bk-class in gr-modular.lisp
       ((control (not (parentheticals-possible path)))
	(parenthetical-refused yes)
	(parenthetical-refused none)))))))


;; ============================================================
(provide "parenthetical")
;; ============================================================
