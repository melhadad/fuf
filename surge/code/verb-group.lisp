;;; -*- Mode:Lisp; Syntax:Common-Lisp; Package: -*-
;;; -----------------------------------------------------------------------
;;; File:         verb-group.lisp
;;; Description:  Grammatical systems for verb group
;;; Author:       Michael Elhadad
;;; Created:      19 Dec 1991
;;; Modified:     18 Aug 1992 Added adverb (inherited from clause)
;;;                5 Jul 1995 SURGE 2.2 VERSION
;;;                           - Fixed problem of wh/inversion in
;;;                             long-distance (Who do you think won?) use do.
;;;                             (embedded no).
;;;               28 Dec 2026 SURGE 2.4 VERSION
;;;                           - Place of the adverb with have and be:
;;;                             Has Ruth already left?  Ruth is always tired.
;;;                           - Added internal-adverb (after SURGE 2.3)
;;;                           - Modals with all 36 tenses: must be sleeping,
;;;                             must have been sleeping (verb-after-modal)
;;;                           - Negation without a finite verb: not to open,
;;;                             not opening (front-not).  Do not be sad.
;;;               29 Dec 2026 - Who opened it: the verb is not fronted
;;;                             (inversion), and any adverb keeps its place:
;;;                             Who probably opened it?
;;;                           - The places of focusing adverbs: just didn't open,
;;;                             didn't just open, has just never opened
;;;                           - Verb phrase ellipsis: Peter did.  Peter wants to.
;;;                             (verb-left-out)
;;;                           - The auxiliary of tag questions (tag-of-verb)
;;;               30 Dec 2026 - Does Ruth have to open the letter?
;;;                             (modal-around-subject)
;;;                           - Ruth doesn't have to open the letter
;;;                           - parenthetical: Ruth has, however, slept.
;;;                           - Ruth seems to sleep (raising.lisp): event can be another
;;;                             verb than that of the process, with a voice of its own
;;;                             (event-voice)
;;;                           - Ruth wants to have slept: the past without a finite verb
;;;                             (past-with-have in types.lisp)
;;; -----------------------------------------------------------------------
;;; FUF - a functional unification-based text generation system. (Ver. 5.4)
;;;
;;; Copyright (c) 1987-2027 by Michael Elhadad.
;;;
;;; Released under the MIT License. See the file LICENSE.
;;; -----------------------------------------------------------------------

(in-package "FUG5")

;;; BRANCH FOR SIMPLE-VERB-GROUP
(def-conj simple-verb-group
  (cat simple-verb-group)
  (generic-cat verb-group)
  (complex none)
  (interrogative ((alt (none #(under yes-no) #(under wh))))) ;; default is not
  (insistence ((alt (no #(under yes)))))           ;; default is not insistent
  (verb-phrase-ellipsis ((alt (no #(under yes)))))
  (alt verb-lexicalization (:demo "Lexicalization of verb")
    (((concept given)
      (lexical-verb ((concept {^ ^ concept})
		     (subcat {^ ^ subcat})
		     (lex {^ ^ lex})
		     (cat lex-verb))))
     ((lex given))))
  (alt verb-polarity (:index polarity)
    (((polarity positive)
      (notf none)
      (front-not none))
     ((polarity #(under negative))
      (alt not-placement
	(;; Ruth did not open the letter.  Do not open the letter.  (see notf-adverb-placement)
	 ((control (not (non-finite-verb #@{^ ending} #@{^2 mood})))
	  (notf ((lex "not") (cat adv)))
	  (front-not none))
	 ;; Without a finite verb it comes first, and there is no do:
	 ;; Ruth tried not to open the letter.  Not opening the letter, she slept.
	 ((control (non-finite-verb #@{^ ending} #@{^2 mood}))
	  (notf none)
	  (front-not ((lex "not") (cat adv)))))))))
  ;; the tensed feature may be the event or any of the auxs.
  (tensed-feature ((person { ^ ^ person})
		   (number { ^ ^ number})
		   (ending { ^ ^ ending})))
  ;; there is always an event verb -- its also called the main verb.
  ;; It is the verb of the process, or a raising verb: Ruth seems to sleep.
  (event ((cat verb)
	  (lex #(external event-lex))))
  (event-voice #(external event-voice))
  (event-copula #(external event-copula))
  ;; deal with modality: allow only one type or no modality at all
  ;; default is no modality
  (alt only-one-modal
      (((epistemic-modality none)
	(deontic-modality none)
	(modality none))
       ;; Said as it is: Ruth takes the bus.
       ((epistemic-modality #(under fact))
	(deontic-modality none)
	(modality none))
       ((epistemic-modality given)
	(deontic-modality none)
	(modality epistemic))
       ((deontic-modality given)
	(epistemic-modality none)
	(modality deontic))))

  (:! tense-selection)
  (:! modality)

  ;; Now, the tense feature should be selected.  Deal
  ;; with voice, interrogative and polarity.
  (:! voice-verb-group)

  (:& focusing-in-verb-group)
  (:! notf-adverb-placement)

  ;; Now fill the slots for auxiliaries if necessary
  (alt (((be-1 none)
	 (cset ((- be-1))))
	((be-1 given)
	 (be-1 ((lex "be")
		(cat verb))))))
  (alt (((be-2 none)
	 (cset ((- be-2))))
	((be-2 given)
	 (be-2 ((lex "be")
		(cat verb))))))
  (alt (((have-1 none)
	 (cset ((- have-1))))
	((have-1 given)
	 (have-1 ((lex "have")
		  (auxiliary yes)
		  (cat verb))))))
  (alt (((have-2 none)
	 (cset ((- have-2))))
	((have-2 given)
	 (have-2 ((lex "have")
		  (auxiliary yes)
		  (cat verb))))))
  (alt (((beg none)
	 (cset ((- beg going-to))))
	((beg given)
	 (beg ((lex "be")
	       (cat verb)))
	 ;; we need to add the going to which is never tensed.  So,
	 ;; make it a cat modal.
	 (going-to ((lex "going to")
		    (cat modal))))))

  (alt aux-specified
       (:wait aux-specified)
       (((aux-specified no)
         (aux none))
        ((aux given))
        ((aux none)
         (cset ((- aux))))))

  (:! verb-left-out)
  (:! tag-of-verb)

  ;; The letter has been carefully opened.
  (alt internal-adverb (:index internal-adverb)
    (((internal-adverb none))
     ((internal-adverb given)
      (alt internal-adverb-place
	(((control (not (has-raised-verb path)))
	  (pattern (dots internal-adverb event dots)))
	 ;; The letter seems to have been carefully opened: it is in raised-verb.
	 ((control (has-raised-verb path))))))))

  ;; Put everything together. Notf and adverb have already been placed.
  ;; For interrogative, the tensed-feature has been fronted, so
  ;; don't put it here
  (alt pattern-interrogative (:index interrogative)
    (((interrogative none)
      (pattern (focusing-over-not front-not dots ellipsis-to aux dots have-1 dots beg dots going-to dots
		    have-2 dots be-1 dots be-2 dots event dots)))
     ((interrogative interrogative)
      ;; If tensed-feature not bound yet, it means aux should be
      ;; fronted by the question.
      (alt aux-or-tensed (:wait {^ tensed-feature lex})
	(((tensed-feature ((lex given))))
	 ((tensed-feature {^ aux}))))
      (alt notf-interrogative
	  (((notf none))
	   ((notf ((gap yes)
		   (lex {^ ^ ^ fronted-not lex})
		   (cat {^ ^ ^ fronted-not cat}))))))
      (alt inversion (:wait aux-specified)
	  (;; No aux, because the subject is asked (see simple-interrogative): the verb is not fronted.
	   ;; Who never owned this book?
	   ((inversion #(under no))
	    ({^ fronted-aux} ((gap yes))))
	   ;; Has Ruth already opened the letter?  Who was never seen?  Is Ruth always tired?
	   ((control (not (eq #@{^ inversion} 'no)))
	    (tensed-feature ((gap yes))))))
      (pattern (focusing-over-not front-not dots ellipsis-to aux dots have-1 dots beg dots going-to dots
		    have-2 dots be-1 dots be-2 dots event dots))))))


(def-alt tense-selection (:index tense)
  (:demo "what is the tense?")
  ;; ***** Done only for case of non-modal finite tense

  ;; SIMPLE TENSES
  (
   ;; tense 2, the default:
   ;; I take the bus.[a]
   ;; The bus is taken by me.[p]
   ((tense present)
    (tpattern ((:st  :equals :rt0)
	       (:st  :none   :rt1)
	       (:et  :none   :rt1)
	       (:rt0 :none   :rt1)))
    (:! aspect-choice)
    (time-frame present)
    (alt present-modality (:index modality)
      (((modality none)
	(simple yes))
       ;; must take
       ((modality given)
	(simple no))))
    (verb-aspect root)
    (tensed-feature ((tense present))))

   ;; Tense 1: past
   ;; I took the bus.[a]
   ;; The bus was taken by me.[p]
   ((tense past)
    (tpattern ((:rt0 :precedes :st)
	       (:st  :none     :rt1)
	       (:et  :none     :rt1)
	       (:rt0 :none     :rt1)))
    (alt past-modality (:index modality)
      (((modality none)
	(control (not (past-with-have path)))
	(simple yes))
       ;; Ruth wants to have taken the bus, having taken the bus
       ((modality none)
	(control (past-with-have path))
	(simple no)
	(first-verb {^ have-1})
	(verb-aspect past-participle))
       ;; must have taken
       ((modality given)
	(simple no)
	(first-verb {^ have-1})
	(verb-aspect past-participle))))
    (time-frame past)
    (:! aspect-choice)
    (tensed-feature ((tense past))))

   ;; tense 3
   ;; I will take the bus.[a]
   ;; The bus will be taken by me.[b]
   ;; for the future tenses, the auxillary "will" is
   ;; treated as a modal.  There is no tensed feature
   ;; and no agreement is necessary.
   ((tense future)
    (tpattern ((:st  :precedes :rt0)
	       (:st  :none     :rt1)
	       (:et  :none     :rt1)
	       (:rt0 :none    :rt1)))
    (:! aspect-choice)
    (simple no)
    (time-frame future)
    (verb-aspect root))

   ;; tense 4
   ;; I had taken the bus.(a)
   ;; The bus had been taken by me.(p)
   ((tense past-perfect)
    (time-frame past)
    (simple no)
    (tpattern ((:rt1 :precedes :st)
	       (:rt0 :precedes :rt1)
	       (:st :none :rt2)
	       (:rt1 :none :rt2)
	       (:rt0 :none :rt2)
	       (:et :none :rt2)))
    (first-verb {^ have-1})
    (tensed-feature ((tense past)))
    (:! aspect-choice)
    (verb-aspect past-participle))

   ;; tense 5
   ;; I have taken the bus
   ;; The bus has been taken by me.
   ((tense  present-perfect)
    (time-frame present)
    (simple no)
    (tpattern ((:rt0 :precedes :rt1)
	       (:rt1 :equals :st)
	       (:st :none :rt2)
	       (:rt1 :none :rt2)
	       (:et :none :rt2)
	       (:rt0 :none :rt2)))
    (first-verb {^ have-1})
    (tensed-feature ((tense present)))
    (:! aspect-choice)
    (verb-aspect past-participle))

   ;; tense 6
   ;; I will have taken the bus.[a]
   ;; The bus will have been taken by me.[p]
   ((tense future-perfect)
    (simple no)
    (time-frame future)
    (tpattern ((:st :precedes :rt0)
	       (:rt0 :precedes :rt1)
	       (:st :none :rt2)
	       (:rt1 :none :rt2)
	       (:et :none :rt2)
	       (:rt0 :none :rt2)))
    (have-1 ((ending root)))
    (:! aspect-choice)
    (verb-aspect past-participle))

   ;; tense 7
   ;; I was taking the bus.(a)
   ;; The bus was being taken by me.(p)
   ((tense past-progressive)
    (simple no)
    (time-frame past)
    (tpattern ((:rt0 :precedes :st)
	       (:rt0 :includes :et)
	       (:st :none :rt1)
	       (:et :none :rt1)
	       (:rt0 :none :rt1)))
    (aspect ((alt aspect-7 (event process))))
    (alt past-progressive-verb
      (((control (not (past-with-have path)))
	(first-verb {^ be-1}))
       ;; to have been taking the bus
       ((control (past-with-have path))
	(first-verb {^ have-1})
	(be-1 ((ending past-participle))))))
    (tensed-feature ((tense past)))
    (verb-aspect present-participle))

   ;; tense 8
   ;; I am taking the bus.(a)
   ;; The bus is being taken by me.(p)
   ((tense present-progressive)
    (simple no)
    (time-frame present)
    (tpattern ((:rt0 :precedes :st)
	       (:rt0 :includes :et)
	       (:st :none :rt1)
	       (:et :none :rt1)
	       (:rt0 :none :rt1)))
    (aspect ((alt aspect-8 (event process))))
    (first-verb {^ be-1})
    (tensed-feature ((tense present)))
    (verb-aspect present-participle))

   ;; tense 9
   ;; I will be taking the bus.(a)
   ;; The bus will be being taken by me.(p)
   ((tense future-progressive)
    (simple no)
    (time-frame future)
    (tpattern ((:st :precedes :rt0)
	       (:rt0 :includes :et)
	       (:st :none :rt1)
	       (:et :none :rt1)
	       (:rt0 :none :rt1)))
    (aspect ((alt aspect-9 (event process))))
    (be-1 ((ending root)))
    (verb-aspect present-participle))

   ;; tense 10
   ;; I was going to take the bus.[a]
   ;; The bus was going to be taken by me.[p]
   ((tense tense-10)
    (time-frame past)
    (tpattern ((:rt1 :precedes :st) (:rt1 :precedes :rt0)
	       (:rt1 :none :rt2) (:st :none :rt2)
	       (:et :none :rt2)))
    (simple no)
    (:! aspect-choice)
    (verb-aspect root)
    (:! going-to-in-past)
    (tensed-feature ((tense past))))

   ;; tense 11
   ;; I am going to take the bus.[a]
   ;; The bus is going to be taken by me.[p]
   ((tense tense-11)
    (time-frame present)
    (tpattern ((:st :equals :rt1) (:rt1 :precedes :rt0)
	       (:st :none :rt2) (:et :none :rt2)
	       (:rt1 :none :rt2) (:rt0 :none :rt2)))
    (simple no)
    (:! aspect-choice)
    (verb-aspect root)
    (first-verb {^ beg})
    (tensed-feature ((tense present))))

   ;; tense 12
   ;; I will be going to take.[a]
   ;; The bus will be going to be taken.[b]
   ((tense tense-12)
    (time-frame future)
    (tpattern ((:st :precedes :rt1)
	       (:rt1 :precedes :rt0)
	       (:st :none :rt2) (:et :none :rt2)
	       (:rt1 :none :rt2) (:rt0 :none :rt2)))
    (simple no)
    (:! aspect-choice)
    (verb-aspect root)
    (beg ((ending root))))

   ;; tense 13
   ;; I was going to have taken the bus.[a]
   ;; The bus was going to have been taken by me.[p]
   ((tense tense-13)
    (simple no)
    (time-frame past)
    (tpattern ((:rt1 :precedes :st) (:rt1 :precedes :rt0)
	       (:rt0 :precedes :rt2) (:st :none :rt3)
	       (:rt0 :none :rt3) (:rt1 :none :rt3)
	       (:rt2 :none :rt3) (:et :none :rt3)))
    (:! aspect-choice)
    (:! going-to-in-past)
    (tensed-feature ((tense past)))
    (have-2 ((ending root)))
    (verb-aspect past-participle))

   ;; tense 14
   ;; I am going to have taken the bus.[a]
   ;; The bus is going to have been taken by me.[p]
   ((tense tense-14)
    (simple no)
    (time-frame present)
    (tpattern ((:st :equals :rt1) (:rt1 :precedes :rt0)
	       (:rt0 :precedes :rt2) (:st :none :rt3)
	       (:rt0 :none :rt3) (:rt1 :none :rt3)
	       (:rt2 :none :rt3)))
    (:! aspect-choice)
    (first-verb {^ beg})
    (tensed-feature ((tense present)))
    (have-2 ((ending root)))
    (verb-aspect past-participle))

   ;; tense 15
   ;; I will be going to have taken the bus.[a]
   ;; The bus will be going to have been taken by me.[p]
   ((tense tense-15)
    (simple no)
    (time-frame future)
    (tpattern ((:st :precedes :rt1) (:rt1 :precedes :rt0)
	       (:rt0 :precedes :rt2) (:st :none :rt3)
	       (:rt0 :none :rt3) (:rt1 :none :rt3)
	       (:rt2 :none :rt3)))
    (:! aspect-choice)
    (beg ((ending root)))
    (have-2 ((ending root)))
    (verb-aspect past-participle))

   ;; tense 16
   ;; I had been taking the bus.[a]
   ;; The bus had been being taken by me.[p]
   ((tense tense-16)
    (simple no)
    (time-frame past)
    (tpattern ((:rt1 :precedes :st) (:rt0 :precedes :rt1)
	       (:rt0 :during :et) (:st :none :rt2)
	       (:rt0 :none :rt2) (:rt1 :none :rt2)))
    (aspect ((alt (process event))))
    (first-verb {^ have-1})
    (tensed-feature ((tense past)))
    (be-1 ((ending past-participle)))
    (verb-aspect present-participle))

   ;; tense 17
   ;; I have been taking the bus.[a]
   ;; The bus has been being taken by me.[p]
   ((tense tense-17)
    (time-frame present)
    (simple no)
    (tpattern ((:rt1 :equals :st) (:rt0 :precedes :rt1)
	       (:rt0 :during :et) (:st :none :rt2)
	       (:rt0 :none :rt2) (:rt1 :none :rt2)))
    (aspect ((alt (process event))))
    (first-verb {^ have-1})
    (tensed-feature ((tense present)))
    (be-1 ((ending past-participle)))
    (verb-aspect present-participle))

   ;; tense 18
   ;; I will have been taking the bus.[a]
   ;; The bus will have been being taken by me.[p]
   ((tense tense-18)
    (time-frame future)
    (simple no)
    (tpattern ((:rt1 :precedes :st) (:rt0 :precedes :rt1)
	       (:rt0 :during :et) (:st :none :rt2)
	       (:rt0 :none :rt2) (:rt1 :none :rt2)))
    (aspect ((alt (process event))))
    (have-1 ((ending root)))
    (be-1 ((ending past-participle)))
    (verb-aspect present-participle))

   ;; tense 19
   ;; I was going to be taking the bus.[a]
   ;; The bus was going to be being taking the bus.[p]
   ((tense tense-19)
    (simple no)
    (time-frame past)
    (tpattern ((:rt1 :precedes :st) (:rt1 :precedes :rt0)
	       (:rt0 :during :et) (:st :none :rt2)
	       (:rt0 :none :rt2) (:rt1 :none :rt2)
	       (:et :none :rt2)))
    (aspect ((alt aspect-19 (process event))))
    (:! going-to-in-past)
    (tensed-feature ((tense past)))
    (be-1 ((ending root)))
    (verb-aspect present-participle))

   ;; tense 20
   ;; I am going to be taking the bus.[a]
   ;; The bus is going to be being taken by me.[p]
   ((tense tense-20)
    (time-frame present)
    (simple no)
    (tpattern ((:rt1 :equals :st) (:rt1 :precedes :rt0)
	       (:rt0 :during :et) (:st :none :rt2)
	       (:rt0 :none :rt2) (:rt1 :none :rt2)
	       (:et :none :rt2)))
    (aspect ((alt aspect-20 (process event))))
    (first-verb {^ beg})
    (tensed-feature ((tense present)))
    (be-1 ((ending root)))
    (verb-aspect present-participle))

   ;; tense 21
   ;; I will be going to be taking the bus.[a]
   ;; The bus will be going to be being taken by me.[p]
   ((tense tense-21)
    (simple no)
    (time-frame future)
    (tpattern ((:st :precedes :rt1) (:rt1 :precedes :rt0)
	       (:rt0 :during :et) (:st :none :rt2)
	       (:rt0 :none :rt2) (:rt1 :none :rt2)
	       (:et :none :rt2)))
    (aspect ((alt aspect-21 (process event))))
    (beg ((ending root)))
    (be-1 ((ending root)))
    (verb-aspect present-participle))

   ;; ***** NO SEMANTICS
   ;; tense 22
   ;; I had been going to take the bus.[a]
   ;; The bus had been going to be taken by me.[p]
   ((tense tense-22)
    (simple no)
    (time-frame past)
    ;; (tpattern ((:rt0 :precedes :et)))
    (first-verb {^ have-1})
    (tensed-feature ((tense past)))
    (beg ((ending past-participle)))
    (verb-aspect root)
    )

   ;; ***** NO SEMANTICS
   ;; tense 23
   ;; I have been going to take the bus.[a]
   ;; The bus has been going to be taken by me.[p]
   ((tense tense-23)
    (simple no)
    (time-frame present)
    ;; (tpattern ((:rt0 :precedes :et)))
    (first-verb {^ have-1})
    (tensed-feature ((tense present)))
    (beg ((ending past-participle)))
    (verb-aspect root)
    )

   ;; ***** NO SEMANTICS
   ;; tense 24
   ;; I will have been going to take the bus.[a]
   ;; The bus will have been going to be taken by me.[p]
   ((tense tense-24)
    (simple no)
    (time-frame future)
    ;; (tpattern ((:rt0 :precedes :et)))
    (have-1 ((ending root)))
    (beg ((ending past-participle)))
    (verb-aspect root)
    )

   ;; tense 25
   ;; I had been going to have taken the bus.[a]
   ;; The bus had been going to have been taken by me.[p]???
   ((tense tense-25)
    (simple no)
    (time-frame past)
    (tpattern ((:rt2 :precedes :st)
	       (:rt1 :precedes :rt2)
	       (:rt1 :precedes :rt0)
	       (:rt0 :precedes :rt3)))
    (:! aspect-choice)
    (verb-aspect past-participle)
    (first-verb {^ have-1})
    (tensed-feature ((tense past)))
    (beg ((ending past-participle)))
    (have-2 ((ending root))))

   ;; tense 26
   ;; I have been going to have taken the bus.[a]
   ;; The bus has been going to have been taken by me.[p]???
   ((tense tense-26)
    (simple no)
    (time-frame present)
    (tpattern ((:rt2 :equals :st)
	       (:rt1 :precedes :rt2)
	       (:rt1 :precedes :rt0)
	       (:rt0 :precedes :rt3)))
    (:! aspect-choice)
    (verb-aspect past-participle)
    (first-verb {^ have-1})
    (tensed-feature ((tense present)))
    (beg ((ending past-participle)))
    (have-2 ((ending root))))

   ;; tense 27
   ;; I will have been going to have taken the bus.[a]
   ;; The bus will have been going to have been taken by me.[p]???
   ((tense tense-27)
    (simple no)
    (time-frame future)
    (tpattern ((:st :precedes  :rt2)
	       (:rt1 :precedes :rt2)
	       (:rt1 :precedes :rt0)
	       (:rt0 :precedes :rt3)))
    (:! aspect-choice)
    (verb-aspect past-participle)
    (have-1 ((ending root)))
    (beg ((ending past-participle)))
    (have-2 ((ending root))))

   ;; tense 28
   ;; I was going to have been taking the bus.[a]
   ;; The bus was going to have been being taken by me.[p]
   ((tense tense-28)
    (simple no)
    (time-frame past)
    (tpattern ((:rt1 :precedes :st) (:rt1 :precedes :rt0)
	       (:rt0 :precedes :rt2) (:rt0 :during :et)))
    (aspect ((alt aspect-28 (event process))))
    (:! going-to-in-past)
    (tensed-feature ((tense past)))
    (have-2 ((ending root)))
    (be-1 ((ending past-participle)))
    (verb-aspect present-participle))

   ;; tense 29
   ;; I am going to have been taking the bus.[a]
   ;; The bus is going to have been being taken by me.[p]
   ((tense tense-29)
    (simple no)
    (time-frame present)
    (tpattern ((:rt1 :equals :st) (:rt1 :precedes :rt0)
	       (:rt0 :precedes :rt2) (:rt0 :during :et)))
    (aspect ((alt aspect-29 (event process))))
    (first-verb {^ beg})
    (tensed-feature ((tense present)))
    (have-2 ((ending root)))
    (be-1 ((ending past-participle)))
    (verb-aspect present-participle))

   ;; tense 30
   ;; I will be going to have been taking the bus.[a]
   ;; The bus will be going to have been being taken by me.[p]
   ((tense tense-30)
    (simple no)
    (time-frame future)
    (tpattern ((:st :precedes :rt1) (:rt1 :precedes :rt0)
	       (:rt0 :precedes :rt2) (:rt0 :during :et)))
    (aspect ((alt aspect-30 (event process))))
    (beg ((ending root)))
    (have-2 ((ending root)))
    (be-1 ((ending past-participle)))
    (verb-aspect present-participle))

   ;; tense 31
   ;; I had been going to be taking the bus.[a]
   ;; The bus had been going to be being taken by me.[p]
   ((tense tense-31)
    (simple no)
    (time-frame past)
    (tpattern ((:rt2 :precedes :st) (:rt1 :precedes :rt2)
	       (:rt1 :precedes :rt0) (:rt0 :during :et)
	       (:st :none :rt3) (:rt0 :none :rt3) (:rt1 :none :rt3)
	       (:rt2 :none :rt3) (:et :none :rt3)))
    (aspect ((alt (process event))))
    (first-verb {^ have-1})
    (tensed-feature ((tense past)))
    (beg ((ending past-participle)))
    (be-1 ((ending root)))
    (verb-aspect present-participle))

   ;; tense 32
   ;; I have been going to be taking the bus.[a]
   ;; The bus has been going to be being taken by me.[p]
   ((tense tense-32)
    (simple no)
    (time-frame present)
    (tpattern ((:rt2 :equals :st) (:rt1 :precedes :rt2)
	       (:rt1 :precedes :rt0) (:rt0 :during :et)
	       (:st :none :rt3) (:rt0 :none :rt3) (:rt1 :none :rt3)
	       (:rt2 :none :rt3) (:et :none :rt3)))
    (aspect ((alt (process event))))
    (first-verb {^ have-1})
    (tensed-feature ((tense present)))
    (beg ((ending past-participle)))
    (be-1 ((ending root)))
    (verb-aspect present-participle))

   ;; tense 33
   ;; I will have been going to be taking the bus.[a]
   ;; The bus will have been going to be being taken by me.[p]
   ((tense tense-33)
    (simple no)
    (time-frame future)
    (tpattern ((:st :precedes :rt1) (:rt1 :precedes :rt2)
	       (:rt1 :precedes :rt0) (:rt0 :during :et)
	       (:st :none :rt3) (:rt0 :none :rt3) (:rt1 :none :rt3)
	       (:rt2 :none :rt3) (:et :none :rt3)))
    (aspect ((alt (process event))))
    (have-1 ((ending root)))
    (beg ((ending past-participle)))
    (be-1 ((ending root)))
    (verb-aspect present-participle))

   ;; tense 34
   ;; I had been going to have been taking the bus.[a]
   ;; The bus had been going to have been being taken by me.[p]
   ((tense tense-34)
    (simple no)
    (time-frame past)
    (tpattern ((:rt2 :precedes :st)
	       (:rt1 :precedes :rt2)
	       (:rt1 :precedes :rt0)
	       (:rt0 :precedes :rt3)
	       (:rt0 :during :et)))
    (aspect ((alt (process event))))
    (first-verb {^ have-1})
    (tensed-feature ((tense past)))
    (have-2 ((ending root)))
    (beg ((ending past-participle)))
    (be-1 ((ending past-participle)))
    (verb-aspect present-participle))

   ;; tense 35
   ;; I have been going to have been taking the bus.[a]
   ;; The bus has been going to have been being taken by me.[p]
   ((tense tense-35)
    (simple no)
    (time-frame present)
    (tpattern ((:st :equals :rt2)
	       (:rt1 :precedes :rt2)
	       (:rt1 :precedes :rt0)
	       (:rt0 :precedes :rt3)
	       (:rt0 :during :et)))
    (aspect ((alt (process event))))
    (first-verb {^ have-1})
    (tensed-feature ((tense present)))
    (have-2 ((ending root)))
    (beg ((ending past-participle)))
    (be-1 ((ending past-participle)))
    (verb-aspect present-participle))

   ;; tense 36
   ;; I will have been going to have been taking the bus.[a]
   ;; The bus will have been going to have been being taken by me.[p]
   ((tense tense-36)
    (simple no)
    (time-frame future)
    (tpattern ((:st :precedes :rt1)
	       (:rt1 :precedes :rt2)
	       (:rt1 :precedes :rt0)
	       (:rt0 :precedes :rt3)
	       (:rt0 :during :et)))
    (aspect ((alt (process event))))
    (have-1 ((ending root)))
    (have-2 ((ending root)))
    (beg ((ending past-participle)))
    (be-1 ((ending past-participle)))
    (verb-aspect present-participle))
   ))


;; I was going to take the bus, but: to have been going to take the bus
(def-alt going-to-in-past
  (((control (not (past-with-have path)))
    (first-verb {^ beg}))
   ((control (past-with-have path))
    (first-verb {^ have-1})
    (beg ((ending past-participle))))))

(def-alt aspect-choice
  (((aspect event)
    (tpattern ((:rt0 :equals :et))))
   ((aspect given)
    (aspect ((alt (stative process))))
    (tpattern ((:rt0 :during :et))))))


(def-alt modality
  (:demo "what modality is used w/ this verb?")
  ;; The first verb of a tense (first-verb) is finite if there is no modal:  is sleeping, was sleeping
  ;; After a modal it is not (verb-after-modal):  must be sleeping, must have been sleeping
  ;; In the future the modal takes the place of will:  must take
  (
   ((modality none)
    %TRACE-OFF%
    (control (control-demo "No modality in this clause."))
    %TRACE-ON%
    (tensed-feature {^ first-verb})
    (alt time-frame (:index time-frame)
      (((time-frame present))
       ((time-frame past))
       ((time-frame future)
	(aux ((lex "will") (cat modal))))
       )))
   ((epistemic-modality inference)
    (:! verb-after-modal)
    (alt (:index time-frame)
	(((time-frame present)
	  (aux ((lex "must") (cat modal))))
	 ((time-frame future)
	  (aux ((lex "will") (cat modal))))
	 ((time-frame past)
	  (aux ((lex "must") (cat modal))))
	 )))
   ((epistemic-modality possible)
    (:! verb-after-modal)
    (alt (:index time-frame)
	(((time-frame present)
	  (aux ((lex "can") (cat modal))))
	 ((time-frame future)
	  (aux ((lex "can") (cat modal))))
	 ((time-frame past)
	  (aux ((lex "could") (cat modal)))))))
   ((epistemic-modality given)
    (:! verb-after-modal)
    (aux ((cat modal)))
    (alt whole-epistemic-modality
      (((control (not (modal-is-divided path)))
	(aux ((lex {^ ^ epistemic-modality}))))
       ((control (modal-is-divided path))
	(:! modal-around-subject)))))
   ((deontic-modality duty)
    (:! verb-after-modal)
    (aux ((lex "must") (cat modal))))
   ((deontic-modality given)
    (:! verb-after-modal)
    (aux ((cat modal)))
    (alt whole-deontic-modality
      (((control (not (modal-is-divided path)))
	(aux ((lex {^ ^ deontic-modality}))))
       ((control (modal-is-divided path))
	(:! modal-around-subject)))))
   ((modality given)
    (:! verb-after-modal)
    (aux ((cat modal)
	  (lex {^ ^ modality}))))
   ))

;; A modal of several words: only the auxiliary is before the subject and before "not"
;; Does Ruth have to open the letter?   Is Ruth going to open the letter?   Had Ruth better open the letter?
;; Ruth doesn't have to open the letter.
(def-alt modal-around-subject
  (((control (not (modal-waits path)))
    (:& modal-in-two))
   ((control (modal-waits path))
    (alt modal-of-subject (:index interrogative)
	 (:wait {^ scope synt-funct})
      (;; Who has to open the letter?   (See simple-interrogative)
       ((interrogative wh)
	({^ scope} ((synt-funct #(under subject))
		    (clause-level ((embedded no)))))
	(aux ((lex #(external modal-given)))))
       ((:& modal-in-two)))))))

(def-conj modal-in-two
  (aux ((lex #(external modal-in-front))))
  (modal-rest ((cat modal)
	       (lex #(external modal-after-subject))))
  (alt modal-rest
    (;; Ruth is going to sleep and so is Peter.
     ((control (so-word (leads-to '{^2} path)))
      (modal-rest ((gap yes))))
     ((control (not (so-word (leads-to '{^2} path)))))))
  (pattern (dots aux dots modal-rest dots have-1 dots be-1 dots be-2 dots event dots)))

(def-alt verb-after-modal
  (;; must take, must be taking, must have taken
   ((control (not (and (eq #@{^ time-frame} 'past)
		       (not (same-place '{^ first-verb} '{^ have-1} path)))))
    (first-verb ((ending root))))
   ;; The past is said with have.  was taking: must have been taking
   ((control (and (eq #@{^ time-frame} 'past)
		  (not (same-place '{^ first-verb} '{^ have-1} path))))
    (have-1 ((ending root)))
    (first-verb ((ending past-participle))))))



(def-alt voice-verb-group (:index event-voice)
  (:wait {^ event lex})
  (
   ;; First: very special case of "to be"
   ;; passive is "to be" - no auxiliary for negation and question
   ((event ((lex "be")))
    (alt simple-be (:index simple)
      ;; for simple tenses, don't add "do"
      (((simple yes)
	(alt imperative-be
	  (;; But: Do not be sad.  Do be careful.
	   ((control (and (eq #@{^2 mood} 'imperative)
			  (or (eq #@{^ polarity} 'negative) (eq #@{^ insistence} 'yes))))
	    (aux ((lex "do") (cat verb)))
	    (aux {^ tensed-feature})
	    (aux-specified yes)
	    (event ((ending root))))
	   ;; (event {^ first-verb})
	   ((control (not (and (eq #@{^2 mood} 'imperative)
			       (or (eq #@{^ polarity} 'negative) (eq #@{^ insistence} 'yes)))))
	    (event {^ tensed-feature})))))
       ((simple no)
	(event ((ending {^ ^ verb-aspect})))))))
   ;; then special case of all copulae: passive is themselves
   ;; and all other verbs at active
   ((alt (((event-voice active))
	  ((event-copula #(under yes)))))
    (alt simple-do (:index simple)
      (
       ;; For simple tenses, the auxillary "do" must be added
       ;; e.g. I do not open the door
       ;; or   Did you open the door?
       ((simple yes)
	(alt simple-polarity (:index polarity)
	  (((polarity negative)   ;; e.g. I did not see it.
	    (alt finite-negative
	      (((control (not (non-finite-verb #@{^ ending} #@{^2 mood})))
		(aux ((lex "do") (cat verb)))
		(aux {^ tensed-feature})
		(event ((ending root))))
	       ;; not to see it, not seeing it
	       ((control (non-finite-verb #@{^ ending} #@{^2 mood}))
		(aux none)
		(aux-specified yes)
		(event {^ tensed-feature})))))
	   ((polarity positive) 	;; e.g. I saw it
	    (alt simple-interrogative (:index interrogative)
                 (:wait {^ scope synt-funct})
	      (;; Who did?
	       ((interrogative wh)
		({^ scope} ((synt-funct #(under subject))
			    (clause-level ((embedded no)))))
		(verb-phrase-ellipsis #(under yes))
		(aux ((lex "do") (cat verb)))
		(aux {^ tensed-feature})
		(inversion no)
		(aux-specified yes)
		(event ((ending root))))
	       (;; When wh question where scope is subject NOT EMBEDDED
		;; don't use aux.
		;; Example: Who do you think really won the prize?
		(interrogative wh)
		({^ scope} ((synt-funct #(under subject))
			    (clause-level ((embedded no)))))
		(aux none)
		(inversion no)
                (aux-specified yes)
		(event { ^ tensed-feature}))
	       ((interrogative interrogative)
		(aux ((lex "do") (cat verb)))
		(aux {^ tensed-feature})
                (aux-specified yes)
		(event ((ending root))))
	       ((alt simple-insistence (:index insistence)
		  (((insistence no)
		    (aux none)
                    (aux-specified yes)
		    (event { ^ tensed-feature}))
		   ((insistence yes)
		    (aux ((lex "do") (cat verb)))
		    (aux {^ tensed-feature})
                    (aux-specified yes)
		    (event ((ending root)))))))))))))
       ((simple no)
	;; there is an aux of one kind or another,
	;; the default ending of the event should be
	;; set event ending???
        (aux-specified yes)
	(event ((ending {^ ^ verb-aspect})))))))
   ((event-voice passive)
    (event-copula no)
    (aux-specified yes)
    (alt passive-simple (:index simple)
      (;; no auxilliary necessarily
       ((simple yes)
	(event ((ending past-participle)))
	(be-2 { ^ tensed-feature}))
       ;; there's an auxilliary
       ((simple no)
	(event ((ending past-participle)))
	(be-2 ((ending { ^ ^ verb-aspect})))))  )) ))


;; For (verb-phrase-ellipsis yes) in the clause: see there.
(def-alt verb-left-out (:index verb-phrase-ellipsis)
  (((verb-phrase-ellipsis no)
    (ellipsis-to none))
   ((verb-phrase-ellipsis #(under yes))
    (alt ellipsis-infinitive
      (;; Peter wants to.   But: Peter wants to be.  Peter wants to have.
       ((control (and (subsume 'infinitive #@{^ ending}) (eq #@{^ simple} 'yes) (eq #@{^ event-voice} 'active)
		      (not (equal #@{^ lex} "be"))))
	(ellipsis-to ((cat phrase) (lex "to"))))
       ((control (not (and (subsume 'infinitive #@{^ ending}) (eq #@{^ simple} 'yes) (eq #@{^ event-voice} 'active)
			   (not (equal #@{^ lex} "be")))))
	(ellipsis-to none))))
    (alt event-left-out (:wait {^ event lex})
      (;; Peter is.  Peter has been.
       ((control (and (equal #@{^ event lex} "be") (not (eq #@{^ event ending} 'present-participle)))))
       ((control (not (and (equal #@{^ event lex} "be") (not (eq #@{^ event ending} 'present-participle)))))
	(event ((gap yes))))))
    ;; The letter was being opened and the parcel was too.
    (alt being-left-out (:wait {^ event lex})
      (((control (eq #@{^ be-2 ending} 'present-participle))
	(be-2 ((gap yes))))
       ((control (not (eq #@{^ be-2 ending} 'present-participle)))))))))


;; The auxiliary of a tag question: Ruth slept, didn't she?   Ruth has slept, hasn't she?
;; For (tag yes) and (tag same) in the clause: see mood.lisp.  tag-aux is not said in the verb group.
(def-alt tag-of-verb
  (((control (not (eq #@{^ tagged} 'yes))))
   ((control (eq #@{^ tagged} 'yes))
    (cset ((- tag-aux)))
    (alt tag-aux (:wait {^ event lex})
      (((control (tag-takes-do path))
	(tag-aux ((lex "do")
		  (cat verb)
		  (:& tag-tense))))
       ;; Ruth is going to sleep, isn't she?   Ruth has to sleep, doesn't she?
       ((control (several-words (modal-of (leads-to '{^} path))))
	(tag-aux ((cat modal)
		  (lex #(external tag-auxiliary)))))
       ((control (and (stringp #@{^ aux lex}) (not (several-words (modal-of (leads-to '{^} path))))))
	(tag-aux ((lex {^2 aux lex})
		  (cat {^2 aux cat})
		  (:& tag-tense))))
       ((control (and (not (stringp #@{^ aux lex})) (not (tag-takes-do path))))
	(tag-aux ((lex {^2 tensed-feature lex})
		  (cat {^2 tensed-feature cat})
		  (auxiliary {^2 tensed-feature auxiliary})
		  (:& tag-tense)))))))))

(def-conj tag-tense
  (person {^2 tensed-feature person})
  (number {^2 tensed-feature number})
  (ending {^2 tensed-feature ending})
  (tense {^2 tensed-feature tense}))


(def-alt notf-adverb-placement (:index polarity)
  ;; For the negation of non-finite verbs see verb-polarity.
  ;; @@TODO: HERE - AUX NONE must wait - for what?????
  (((polarity positive)
    (adverb none)
    (focusing-over-adverb none)
    (focusing-adverb none)
    (parenthetical none))
   ;; No adverb after the last word that is said: Peter never did.  Peter always is.
   ((polarity positive)
    (verb-phrase-ellipsis #(under yes))
    (pattern (dots front-not parenthetical focusing-over-adverb adverb focusing-adverb ellipsis-to aux dots)))
   (
    (alt aux-notf (:index aux)
         (:wait aux-specified)
      (((aux given)
	(pattern (dots aux notf parenthetical focusing-over-adverb adverb focusing-adverb dots)))
       ((aux none)
	(alt have-1-notf (:index have-1)
	  (((have-1 given)
	    (pattern (dots have-1 notf parenthetical focusing-over-adverb adverb focusing-adverb dots)))
	   ((have-1 none)
	    (alt beg-notf (:index beg)
	      (((beg given)
		(pattern (dots beg notf parenthetical focusing-over-adverb adverb focusing-adverb dots)))
	       ((beg none)
		(alt have-2-notf (:index have-2)
		  (((have-2 given)
		    (pattern (dots have-2 notf parenthetical focusing-over-adverb adverb focusing-adverb dots)))
		   ((have-2 none)
		    (alt be-1-notf (:index be-1)
		      (((be-1 given)
			(pattern (dots be-1 notf parenthetical focusing-over-adverb adverb focusing-adverb dots)))
		       ((be-1 none)
			(alt be-2-notf (:index be-2)
			  (((be-2 given)
			    (pattern (dots be-2 notf parenthetical focusing-over-adverb adverb focusing-adverb dots)))
			   ((be-2 none)
			    ;; there are no aux'es but the polarity
			    ;; is negative.  It must be the "be"
			    ;; special case: I am not a tree.
			    ;; or else there is only an adverb:
			    ;; "I never do it."
			    ;; A finite "be" comes first: I am never tired.
			    ;; Not at the end of a relative clause
			    ;; or an embedded question:
			    ;; The house where your mother currently is.
			    (alt be-notf
			      (((ending given)
				(pattern (dots parenthetical focusing-over-adverb adverb focusing-adverb dots event notf dots)))
			       ((event ((lex "be")))
				(alt be-last
				  ((({^ scope} ((synt-funct #(under subject))))
				    (pattern (dots event notf parenthetical focusing-over-adverb adverb focusing-adverb dots)))
				   (({^ generic-mood} relative)
				    (pattern (dots parenthetical focusing-over-adverb adverb focusing-adverb dots event notf dots)))
				   (({^ mood} #(under wh-nominal))
				    (pattern (dots parenthetical focusing-over-adverb adverb focusing-adverb dots event notf dots)))
				   ((pattern (dots event notf parenthetical focusing-over-adverb adverb focusing-adverb dots))))))
			       ((pattern (dots parenthetical focusing-over-adverb adverb focusing-adverb dots event notf dots)))))))
			  )))
		      )))
		  )))
	      )))
	  )))
      )))
  )


(store-verbs '(("run up" "runs up" "ran up" "running up" "run up")
	       ("open" "opens" "opened" "opening" "opened")))

;; ============================================================
(provide "verb-group")
;; ============================================================
