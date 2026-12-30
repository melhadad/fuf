;;; -*- Mode:Lisp; Syntax:Common-Lisp;  -*-
;;; -----------------------------------------------------------------------
;;; File:         tpat.lisp
;;; Description:  The tpattern routines (for tense determination)
;;; Author:       David Robinowitz
;;; Created:       1 Jun 1990
;;; Modified:     24 July 1990
;;;               07 Apr 1991 (Michael Elhadad: added comments, fixed few
;;;               bugs.  Not tested properly yet)
;;;              30 Dec 2026 SURGE 2.4 VERSION: rewritten.  Patterns that
;;;               contradict each other do not unify, whatever times they
;;;               relate; find-tense: the simplest tense for a pattern
;;; -----------------------------------------------------------------------
;;; FUF - a functional unification-based text generation system. (Ver. 5.4)
;;;
;;; Copyright (c) 1987-2027 by Michael Elhadad.
;;;
;;; Released under the MIT License. See the file LICENSE.
;;; -----------------------------------------------------------------------

;;; tpattern stands for "temporal pattern": the semantics of tense, as relations between
;;;   :st            the speech time
;;;   :et            the event time, when what the clause describes happens
;;;   :rt0 ... :rt4  reference times
;;; Each of them is an interval of time.  An event in the past is
;;;   (tpattern ((:et :before :st)))                                        Ruth read the letter.
;;; Reference times are for relations with more steps:
;;;   (tpattern ((:rt0 :precedes :rt1) (:rt1 :precedes :st)))               Ruth had read the letter.
;;;   (tpattern ((:st :equals :rt1) (:rt1 :precedes :rt0)))                 Ruth is going to read the letter.
;;; :rt0 is next to the event: it is the event time, or, for a process or a state, it lies during it.  This is
;;; aspect, event by default:
;;;   (tpattern ((:rt0 :precedes :st) (:rt0 :during :et)))                  Ruth was reading the letter.
;;;   (aspect process) (tpattern ((:rt0 :precedes :st) (:rt0 :during :et))) Ruth read the letter.
;;;
;;; The relations are those of Allen (1983, Communications of the ACM 26:11):
;;;   :before    A is over before B starts            :meets     B starts when A ends
;;;   :overlaps  A starts first and ends during B     :equals    the same interval
;;;   :during    A is inside B                        :in        the same, also with a common start or end
;;;   :precedes  :before, :meets or :overlaps         :includes  one of the two is in the other, or they are equal
;;;   :any       any of them
;;; Two more are for the grammar:
;;;   :none      there is no relation.  (:st :none :rt1): this tense has no :rt1, and none of the times after it
;;;   :given     the other pattern must have a relation between the two
;;;
;;; tpattern is a procedural type of FUF (see the FUF manual).  Two patterns unify if there can be intervals for which
;;; both are true: (:et :before :st) and ((:rt0 :equals :et) (:rt0 :equals :st)) do not unify.  The relations that
;;; follow from the others are computed as in Allen's paper, but they are not added to the result.

(in-package "FUG5")

(defparameter *tpattern-times* '(:et :st :rt0 :rt1 :rt2 :rt3 :rt4))

;; ------------------------------------------------------------
;; RELATIONS BETWEEN INTERVALS
;; ------------------------------------------------------------
;; A set of Allen's 13 relations is a number with 13 bits

(defparameter *allen-relations* '(b m o s d f e bi mi oi si di fi)
  "before, meets, overlaps, starts, during, finishes, equals, and the inverses of the first six")

(defun allen-set (&rest relations)
  (reduce #'logior relations :key #'(lambda (r) (ash 1 (position r *allen-relations*))) :initial-value 0))

(defparameter *all-relations* (1- (ash 1 13)))

(defparameter *tpattern-operators*
  (list (list :equals   (allen-set 'e))
	(list :before   (allen-set 'b))
	(list :meets    (allen-set 'm))
	(list :overlaps (allen-set 'o))
	(list :precedes (allen-set 'b 'm 'o))
	(list :during   (allen-set 'd))
	(list :in       (allen-set 's 'd 'f))
	(list :includes (allen-set 'e 's 'd 'f 'si 'di 'fi))
	(list :any      *all-relations*)))

(defun interval-relation (a b)
  "The relation, as a set of one, between two intervals (start . end)"
  (destructuring-bind (a1 . a2) a
    (destructuring-bind (b1 . b2) b
      (allen-set (cond ((< a2 b1) 'b)
		       ((= a2 b1) 'm)
		       ((< b2 a1) 'bi)
		       ((= b2 a1) 'mi)
		       ((= a1 b1) (cond ((= a2 b2) 'e) ((< a2 b2) 's) (t 'si)))
		       ((= a2 b2) (if (> a1 b1) 'f 'fi))
		       ((< a1 b1) (if (< a2 b2) 'o 'di))
		       ((< a2 b2) 'd)
		       (t 'oi))))))

(defun allen-table ()
  "What A and C can be, if A is x to B and B is y to C.  Six points are enough for all the places of three intervals."
  (let ((table (make-array '(13 13) :initial-element 0))
	(intervals (loop for i from 0 to 5 append (loop for j from (1+ i) to 5 collect (cons i j)))))
    (dolist (a intervals table)
      (dolist (b intervals)
	(dolist (c intervals)
	  (let ((x (1- (integer-length (interval-relation a b))))
		(y (1- (integer-length (interval-relation b c)))))
	    (setf (aref table x y) (logior (aref table x y) (interval-relation a c)))))))))

(defparameter *allen-table* (allen-table))

(defun inverse-relations (set)
  (let ((inverse 0))
    (dotimes (i 13 inverse)
      (when (logbitp i set)
	(setf inverse (logior inverse (ash 1 (cond ((< i 6) (+ i 7)) ((= i 6) 6) (t (- i 7))))))))))

(defun compose-relations (set1 set2)
  (if (or (= set1 *all-relations*) (= set2 *all-relations*))
      *all-relations*
    (let ((composed 0))
      (dotimes (x 13 composed)
	(when (logbitp x set1)
	  (dotimes (y 13)
	    (when (logbitp y set2)
	      (setf composed (logior composed (aref *allen-table* x y))))))))))

;; ------------------------------------------------------------
;; PATTERNS
;; ------------------------------------------------------------
;; A pattern is read into a graph, an array: for each two times nil (nothing is said), :none, :given, or a set of
;; relations.  The other direction has the inverse.

(defun time-number (time) (position time *tpattern-times*))

(defun unify-relations (value1 value2)
  "Of two values in graphs; :fail if they contradict each other"
  (cond ((eql value1 value2) value1)
	((eq value1 :given) (if (and (integerp value2) (/= value2 *all-relations*)) value2 :fail))
	((eq value2 :given) (unify-relations value2 value1))
	((null value1) value2)
	((null value2) value1)
	((or (eq value1 :none) (eq value2 :none)) :fail)
	((zerop (logand value1 value2)) :fail)
	(t (logand value1 value2))))

(defun tpattern-graph (pattern)
  "The graph of a pattern, or :fail if it contradicts itself or is not a pattern: ((:et :sooner :st)), (:et :before :st)"
  (unless (tpattern-syntax pattern) (return-from tpattern-graph :fail))
  (let ((graph (make-array '(7 7) :initial-element nil)))
    (loop for (time1 operator time2) in pattern
	  do (let* ((i (time-number time1))
		    (j (time-number time2))
		    (value (or (second (assoc operator *tpattern-operators*)) operator))
		    (new (if (aref graph i j) (unify-relations (aref graph i j) value) value)))
	       (when (eq new :fail) (return-from tpattern-graph :fail))
	       (setf (aref graph i j) new
		     (aref graph j i) (if (integerp new) (inverse-relations new) new))))
    graph))

(defun merge-graphs (graph1 graph2)
  "The graph of what both say, or :fail"
  (if (or (eq graph1 :fail) (eq graph2 :fail))
      :fail
    (let ((merged (make-array '(7 7))))
      (dotimes (i 7 merged)
	(dotimes (j 7)
	  (let ((value (unify-relations (aref graph1 i j) (aref graph2 i j))))
	    (when (eq value :fail) (return-from merge-graphs :fail))
	    (setf (aref merged i j) value)))))))

(defun missing-time (graph)
  "The number of the first reference time that the pattern says there is not"
  (loop for i from (time-number :rt0) to (time-number :rt4)
	when (eq (aref graph (time-number :st) i) :none) return i))

(defun tpattern-closure (graph)
  "All that follows from a graph, or :fail if there are no intervals for it"
  (let ((closure (make-array '(7 7)))
	(missing (or (missing-time graph) 7))
	(changed t))
    (dotimes (i 7)
      (dotimes (j 7)
	(let ((value (aref graph i j)))
	  (when (and (integerp value) (or (>= i missing) (>= j missing)))
	    (return-from tpattern-closure :fail))
	  (setf (aref closure i j) (cond ((= i j) (logand (allen-set 'e) (if (integerp value) value *all-relations*)))
					 ((integerp value) value)
					 (t *all-relations*))))))
    (loop while changed
	  do (setf changed nil)
	     (dotimes (k missing)
	       (dotimes (i missing)
		 (dotimes (j missing)
		   (let* ((old (aref closure i j))
			  (new (logand old (compose-relations (aref closure i k) (aref closure k j)))))
		     (when (zerop new) (return-from tpattern-closure :fail))
		     (unless (= new old)
		       (setf (aref closure i j) new
			     changed t)))))))
    closure))

(defun graph-tpattern (graph)
  "The pattern of a graph, always in the same order"
  (let ((pattern nil))
    (dotimes (i 7 (nreverse pattern))
      (loop for j from i below 7
	    for value = (aref graph i j)
	    when value
	    do (flet ((operator (set) (first (find set *tpattern-operators* :key #'second))))
		 (let ((time1 (elt *tpattern-times* i)) (time2 (elt *tpattern-times* j)))
		   (push (cond ((not (integerp value)) (list time1 value time2))
			       ((operator value) (list time1 (operator value) time2))
			       (t (list time2 (operator (inverse-relations value)) time1)))
			 pattern)))))))

;; Top level function: unify two tpattern values.
(defun tpattern-unify (pattern1 pattern2 &optional path)
  (declare (ignore path))
  (let ((graph (merge-graphs (tpattern-graph pattern1) (tpattern-graph pattern2))))
    (if (or (eq graph :fail) (eq (tpattern-closure graph) :fail))
	:fail
      (graph-tpattern graph))))

;; The syntax checker for tpatterns.  Is used by fd-p when registered with FUF.
(defun tpattern-syntax (pattern)
  (if (and (listp pattern)
	   (every #'(lambda (relation)
		      (and (listp relation)
			   (= (length relation) 3)
			   (time-number (first relation))
			   (or (member (second relation) '(:none :given)) (assoc (second relation) *tpattern-operators*))
			   (time-number (third relation))))
		  pattern))
      t
    (values nil "tpattern ({(<time> <relation> <time>)}*), as in (tpattern ((:et :before :st)))")))

;; -----------------------------------------------------------------------
;; Register tpattern-unify as the procedural unification method for the
;; attribute tpattern with FUF.
;; -----------------------------------------------------------------------
(define-procedural-type 'tpattern #'tpattern-unify :syntax #'tpattern-syntax)

;; ------------------------------------------------------------
;; THE TENSE OF A PATTERN
;; ------------------------------------------------------------
;; The patterns of the tenses are in tense-selection, and what aspect adds to them in aspect-choice (verb-group.lisp).

(defun alt-branches (name) (car (last (gethash name *fuf-systems*))))

(defun tense-tpattern (branch aspect)
  "What a branch of tense-selection says of the times, for an event, a process or a stative; :fail if it cannot be one"
  (let ((pattern (second (assoc 'tpattern branch))))
    (cond ((find 'aspect-choice branch :key #'second)
	   (append pattern
		   (second (assoc 'tpattern (if (eq aspect 'event)
						(first (alt-branches 'aspect-choice))
					      (second (alt-branches 'aspect-choice)))))))
	  ;; Progressive tenses:  *Ruth is knowing the letter
	  ((eq aspect 'stative) :fail)
	  (t pattern))))

(defun tense-says (tense pattern &optional (aspect 'event))
  "Can the tense with this name say the pattern?"
  (let ((branch (find-if #'(lambda (branch) (subsume (second (assoc 'tense branch)) tense)) (alt-branches 'tense-selection))))
    (or (null branch)
	(let ((said (tense-tpattern branch aspect)))
	  (not (or (eq said :fail) (eq (tpattern-unify pattern said) :fail)))))))

(defun relations-added (pattern closure)
  "How many relations of pattern do not follow from what the input says?"
  (count-if #'(lambda (relation)
		(let ((set (second (assoc (second relation) *tpattern-operators*))))
		  (and set
		       (/= 0 (logandc2 (aref closure (time-number (first relation)) (time-number (third relation))) set)))))
	    pattern))

(defun find-tense (pattern &optional (aspect 'event))
  "The simplest tense that can say the pattern, or nil: the one with the fewest reference times, then the one that adds
   the least to the pattern, then the present, then the first in tense-selection:
   (:st :during :et)  Ruth is reading the letter, and not: was reading"
  (let* ((graph (tpattern-graph pattern))
	 (closure (if (eq graph :fail) :fail (tpattern-closure graph)))
	 (best nil)
	 (best-cost 0))
    (unless (eq closure :fail)
      (dolist (branch (alt-branches 'tense-selection) best)
	(let ((said (tense-tpattern branch aspect)))
	  (unless (or (eq said :fail) (eq (tpattern-unify pattern said) :fail))
	    (let ((cost (+ (* 100 (missing-time (tpattern-graph said)))
			   (* 10 (relations-added said closure))
			   (if (eq (second (assoc 'time-frame branch)) 'present) 0 1))))
	      (when (or (null best) (< cost best-cost))
		(setf best (second (assoc 'tense branch))
		      best-cost cost)))))))))


(provide "tpat")
