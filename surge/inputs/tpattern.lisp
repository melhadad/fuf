;;; -*- Mode:Lisp; Syntax:Common-Lisp; Package: FUG5 -*-
;;; -----------------------------------------------------------------------
;;; File:         tpattern.lisp
;;; Description:  Inputs with a temporal pattern in the place of a tense
;;; Created:      30 Dec 2026
;;; Package:      FUG5
;;; -----------------------------------------------------------------------

(in-package "FUG5")

;; (tpattern ((:et :before :st))) says when the event is, and SURGE finds the tense:
;; "Ruth read the letter."  See code/tpat.lisp for the times and their relations.
;; First the 36 tenses, each from its own pattern, then other patterns.

(def-test tpattern-ruth-read-the-letter
  "Ruth read the letter."
  ((cat clause)
   (tpattern ((:rt0 :precedes :st)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-reads-the-letter
  "Ruth reads the letter."
  ((cat clause)
   (tpattern ((:st :equals :rt0)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-will-read-the-letter
  "Ruth will read the letter."
  ((cat clause)
   (tpattern ((:st :precedes :rt0)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-had-read-the-letter
  "Ruth had read the letter."
  ((cat clause)
   (tpattern ((:rt1 :precedes :st) (:rt0 :precedes :rt1)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-has-read-the-letter
  "Ruth has read the letter."
  ((cat clause)
   (tpattern ((:st :equals :rt1) (:rt0 :precedes :rt1)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-will-have-read-the-letter
  "Ruth will have read the letter."
  ((cat clause)
   (tpattern ((:st :precedes :rt1) (:rt0 :precedes :rt1)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-was-reading-the-letter
  "Ruth was reading the letter."
  ((cat clause)
   (tpattern ((:rt0 :precedes :st) (:rt0 :during :et)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-is-reading-the-letter
  "Ruth is reading the letter."
  ((cat clause)
   (tpattern ((:st :equals :rt0) (:rt0 :during :et)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-will-be-reading-the-letter
  "Ruth will be reading the letter."
  ((cat clause)
   (tpattern ((:st :precedes :rt0) (:rt0 :during :et)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-was-going-to-read-the-letter
  "Ruth was going to read the letter."
  ((cat clause)
   (tpattern ((:rt1 :precedes :st) (:rt1 :precedes :rt0)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-is-going-to-read-the-letter
  "Ruth is going to read the letter."
  ((cat clause)
   (tpattern ((:st :equals :rt1) (:rt1 :precedes :rt0)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-will-be-going-to-read-the-letter
  "Ruth will be going to read the letter."
  ((cat clause)
   (tpattern ((:st :precedes :rt1) (:rt1 :precedes :rt0)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-was-going-to-have-read-the-letter
  "Ruth was going to have read the letter."
  ((cat clause)
   (tpattern ((:rt1 :precedes :st) (:rt1 :precedes :rt0) (:rt0 :precedes :rt2)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-is-going-to-have-read-the-letter
  "Ruth is going to have read the letter."
  ((cat clause)
   (tpattern ((:st :equals :rt1) (:rt1 :precedes :rt0) (:rt0 :precedes :rt2)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-will-be-going-to-have-read-the-letter
  "Ruth will be going to have read the letter."
  ((cat clause)
   (tpattern ((:st :precedes :rt1) (:rt1 :precedes :rt0) (:rt0 :precedes :rt2)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-had-been-reading-the-letter
  "Ruth had been reading the letter."
  ((cat clause)
   (tpattern ((:rt1 :precedes :st) (:rt0 :precedes :rt1) (:rt0 :during :et)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-has-been-reading-the-letter
  "Ruth has been reading the letter."
  ((cat clause)
   (tpattern ((:st :equals :rt1) (:rt0 :precedes :rt1) (:rt0 :during :et)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-will-have-been-reading-the-letter
  "Ruth will have been reading the letter."
  ((cat clause)
   (tpattern ((:st :precedes :rt1) (:rt0 :precedes :rt1) (:rt0 :during :et)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-was-going-to-be-reading-the-letter
  "Ruth was going to be reading the letter."
  ((cat clause)
   (tpattern ((:rt1 :precedes :st) (:rt1 :precedes :rt0) (:rt0 :during :et)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-is-going-to-be-reading-the-letter
  "Ruth is going to be reading the letter."
  ((cat clause)
   (tpattern ((:st :equals :rt1) (:rt1 :precedes :rt0) (:rt0 :during :et)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-will-be-going-to-be-reading-the-letter
  "Ruth will be going to be reading the letter."
  ((cat clause)
   (tpattern ((:st :precedes :rt1) (:rt1 :precedes :rt0) (:rt0 :during :et)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-had-been-going-to-read-the-letter
  "Ruth had been going to read the letter."
  ((cat clause)
   (tpattern ((:rt2 :precedes :st) (:rt1 :precedes :rt2) (:rt1 :precedes :rt0)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-has-been-going-to-read-the-letter
  "Ruth has been going to read the letter."
  ((cat clause)
   (tpattern ((:st :equals :rt2) (:rt1 :precedes :rt2) (:rt1 :precedes :rt0)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-will-have-been-going-to-read-the-letter
  "Ruth will have been going to read the letter."
  ((cat clause)
   (tpattern ((:st :precedes :rt2) (:rt1 :precedes :rt2) (:rt1 :precedes :rt0)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-had-been-going-to-have-read-the-letter
  "Ruth had been going to have read the letter."
  ((cat clause)
   (tpattern ((:rt2 :precedes :st)
              (:rt1 :precedes :rt2)
              (:rt1 :precedes :rt0)
              (:rt0 :precedes :rt3)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-has-been-going-to-have-read-the-letter
  "Ruth has been going to have read the letter."
  ((cat clause)
   (tpattern ((:st :equals :rt2)
              (:rt1 :precedes :rt2)
              (:rt1 :precedes :rt0)
              (:rt0 :precedes :rt3)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-will-have-been-going-to-have-read-the-letter
  "Ruth will have been going to have read the letter."
  ((cat clause)
   (tpattern ((:st :precedes :rt2)
              (:rt1 :precedes :rt2)
              (:rt1 :precedes :rt0)
              (:rt0 :precedes :rt3)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-was-going-to-have-been-reading-the-letter
  "Ruth was going to have been reading the letter."
  ((cat clause)
   (tpattern ((:rt1 :precedes :st)
              (:rt1 :precedes :rt0)
              (:rt0 :precedes :rt2)
              (:rt0 :during :et)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-is-going-to-have-been-reading-the-letter
  "Ruth is going to have been reading the letter."
  ((cat clause)
   (tpattern ((:st :equals :rt1)
              (:rt1 :precedes :rt0)
              (:rt0 :precedes :rt2)
              (:rt0 :during :et)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-will-be-going-to-have-been-reading-the-letter
  "Ruth will be going to have been reading the letter."
  ((cat clause)
   (tpattern ((:st :precedes :rt1)
              (:rt1 :precedes :rt0)
              (:rt0 :precedes :rt2)
              (:rt0 :during :et)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-had-been-going-to-be-reading-the-letter
  "Ruth had been going to be reading the letter."
  ((cat clause)
   (tpattern ((:rt2 :precedes :st)
              (:rt1 :precedes :rt2)
              (:rt1 :precedes :rt0)
              (:rt0 :during :et)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-has-been-going-to-be-reading-the-letter
  "Ruth has been going to be reading the letter."
  ((cat clause)
   (tpattern ((:st :equals :rt2)
              (:rt1 :precedes :rt2)
              (:rt1 :precedes :rt0)
              (:rt0 :during :et)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-will-have-been-going-to-be-reading-the-letter
  "Ruth will have been going to be reading the letter."
  ((cat clause)
   (tpattern ((:st :precedes :rt2)
              (:rt1 :precedes :rt2)
              (:rt1 :precedes :rt0)
              (:rt0 :during :et)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-had-been-going-to-have-been-reading-the-letter
  "Ruth had been going to have been reading the letter."
  ((cat clause)
   (tpattern ((:rt2 :precedes :st)
              (:rt1 :precedes :rt2)
              (:rt1 :precedes :rt0)
              (:rt0 :precedes :rt3)
              (:rt0 :during :et)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-has-been-going-to-have-been-reading-the-letter
  "Ruth has been going to have been reading the letter."
  ((cat clause)
   (tpattern ((:st :equals :rt2)
              (:rt1 :precedes :rt2)
              (:rt1 :precedes :rt0)
              (:rt0 :precedes :rt3)
              (:rt0 :during :et)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-will-have-been-going-to-have-been-reading-the-letter
  "Ruth will have been going to have been reading the letter."
  ((cat clause)
   (tpattern ((:st :precedes :rt2)
              (:rt1 :precedes :rt2)
              (:rt1 :precedes :rt0)
              (:rt0 :precedes :rt3)
              (:rt0 :during :et)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-read-the-letter-event-time
  "Ruth read the letter."
  ((cat clause)
   (tpattern ((:et :before :st)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-will-read-the-letter-event-time
  "Ruth will read the letter."
  ((cat clause)
   (tpattern ((:st :before :et)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-is-reading-the-letter-event-time
  "Ruth is reading the letter."
  ((cat clause)
   (tpattern ((:st :during :et)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-has-read-the-letter-event-time
  "Ruth has read the letter."
  ((cat clause)
   (tpattern ((:et :before :rt1) (:rt1 :equals :st)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-had-read-the-letter-event-time
  "Ruth had read the letter."
  ((cat clause)
   (tpattern ((:et :before :rt1) (:rt1 :before :st)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-will-have-read-the-letter-event-time
  "Ruth will have read the letter."
  ((cat clause)
   (tpattern ((:st :before :rt1) (:et :before :rt1)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-reads-the-letter-event-time
  "Ruth reads the letter."
  ((cat clause)
   (tpattern ((:et :equals :st)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-reads-the-letter-an-empty-pattern
  "Ruth reads the letter."
  ((cat clause)
   (tpattern ())
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-will-have-read-the-letter-event-after-the-speech-time
  "Ruth will have read the letter."
  ((cat clause)
   (tpattern ((:st :precedes :rt0) (:rt0 :precedes :rt1)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-read-the-letter-in-the-process
  "Ruth read the letter."
  ((cat clause)
   (proc ((type material) (tpattern ((:et :before :st))) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-read-the-letter-in-the-clause-and-in-the-process
  "Ruth read the letter."
  ((cat clause)
   (tpattern ((:et :before :st)))
   (proc ((type material) (tpattern ((:rt0 :precedes :st))) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-read-the-letter-and-its-tense
  "Ruth read the letter."
  ((cat clause)
   (tpattern ((:et :before :st)))
   (tense past)
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-read-the-letter-a-process
  "Ruth read the letter."
  ((cat clause)
   (aspect process)
   (tpattern ((:rt0 :precedes :st) (:rt0 :during :et)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-knows-the-letter-a-stative
  "Ruth knows the letter."
  ((cat clause)
   (aspect stative)
   (tpattern ((:st :during :et)))
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (phenomenon ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-knew-the-letter-a-stative
  "Ruth knew the letter."
  ((cat clause)
   (aspect stative)
   (tpattern ((:rt0 :before :st) (:rt0 :during :et)))
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (phenomenon ((cat common) (lex "letter")))))))

(def-test tpattern-did-ruth-read-the-letter
  "Did Ruth read the letter?"
  ((cat clause)
   (tpattern ((:et :before :st)))
   (mood yes-no)
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-what-will-ruth-read
  "What will Ruth read?"
  ((cat clause)
   (tpattern ((:st :before :et)))
   (mood wh)
   (scope {^ partic affected})
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-didnt-read-the-letter
  "Ruth didn't read the letter."
  ((cat clause)
   (tpattern ((:et :before :st)))
   (polarity negative)
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-the-letter-was-read-by-ruth
  "The letter was read by Ruth."
  ((cat clause)
   (tpattern ((:et :before :st)))
   (proc ((type material) (voice passive) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-must-have-read-the-letter
  "Ruth must have read the letter."
  ((cat clause)
   (tpattern ((:et :before :st)))
   (epistemic-modality "must")
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-it-was-ruth-who-read-the-letter
  "It was Ruth who read the letter."
  ((cat clause)
   (tpattern ((:et :before :st)))
   (cleft ((on {^2 partic agent})))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-has-stopped-reading-the-letter
  "Ruth has stopped reading the letter."
  ((cat clause)
   (tpattern ((:et :before :rt1) (:rt1 :equals :st)))
   (raising ((lex "stop") (complement ((mood present-participle)))))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-itll-stop-raining
  "It'll stop raining."
  ((cat clause)
   (tpattern ((:st :before :et)))
   (raising ((lex "stop") (complement ((mood present-participle)))))
   (proc ((type natural-phenom) (lex "rain")))))

(def-test tpattern-peter-believes-that-ruth-read-the-letter
  "Peter believes that Ruth read the letter."
  ((cat clause)
   (proc ((type mental) (lex "believe")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tpattern ((:et :before :st)))
                         (proc ((type material) (lex "read")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (lex "letter")))))))))))

(def-test tpattern-peter-believes-that-ruth-will-read-the-letter
  "Peter believes that Ruth will read the letter."
  ((cat clause)
   (proc ((type mental) (lex "believe")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tpattern ((:st :before :et)))
                         (proc ((type material) (lex "read")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (lex "letter")))))))))))

(def-test tpattern-ruth-wants-to-have-read-the-letter
  "Ruth wants to have read the letter."
  ((cat clause)
   (proc ((type mental) (lex "want")))
   (partic ((processor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (phenomenon ((cat clause)
                         (tpattern ((:et :before :st)))
                         (mood to-infinitive)
                         (controlled {^ partic agent})
                         (proc ((type material) (lex "read")))
                         (partic ((agent ((index {^4 processor index})))
                                  (affected ((cat common) (lex "letter")))))))))))

(def-test tpattern-ruth-wanted-to-read-the-letter
  "Ruth wanted to read the letter."
  ((cat clause)
   (tpattern ((:et :before :st)))
   (proc ((type mental) (lex "want")))
   (partic ((processor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (phenomenon ((cat clause)
                         (tpattern ((:et :before :st)))
                         (mood to-infinitive)
                         (controlled {^ partic agent})
                         (proc ((type material) (lex "read")))
                         (partic ((agent ((index {^4 processor index})))
                                  (affected ((cat common) (lex "letter")))))))))))

(def-test tpattern-ruth-read-the-letter-and-peter-the-book
  "Ruth read the letter and Peter the book."
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (tpattern ((:et :before :st)))
                (proc ((type material) (lex "read")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (tpattern ((:et :before :st)))
                (proc ((type material) (lex "read")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter")))
                         (affected ((cat common) (lex "book"))))))))))

(def-test tpattern-ruth-read-the-letter-and-peter-will-read-the-book
  "Ruth read the letter and Peter will read the book."
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (tpattern ((:et :before :st)))
                (proc ((type material) (lex "read")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (tpattern ((:st :before :et)))
                (proc ((type material) (lex "read")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter")))
                         (affected ((cat common) (lex "book"))))))))))

(def-test tpattern-refused-event-before-and-after-the-speech-time
  "<fail>"
  ((cat clause)
   (tpattern ((:et :before :st) (:st :before :et)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-refused-a-circle-of-three
  "<fail>"
  ((cat clause)
   (tpattern ((:et :before :rt1) (:rt1 :before :st) (:st :before :et)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-refused-past-and-future
  "<fail>"
  ((cat clause)
   (tense past)
   (tpattern ((:st :before :et)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-refused-future-and-past-in-the-process
  "<fail>"
  ((cat clause)
   (tpattern ((:st :before :et)))
   (proc ((type material) (tpattern ((:et :before :st))) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-refused-present-progressive-of-a-stative
  "<fail>"
  ((cat clause)
   (aspect stative)
   (tense present-progressive)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (phenomenon ((cat common) (lex "letter")))))))

(def-test tpattern-refused-future-in-an-infinitive
  "<fail>"
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "want")))
   (partic ((processor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (phenomenon ((cat clause)
                         (tpattern ((:st :before :et)))
                         (mood to-infinitive)
                         (controlled {^ partic agent})
                         (proc ((type material) (lex "read")))
                         (partic ((agent ((index {^4 processor index})))
                                  (affected ((cat common) (lex "letter")))))))))))

(def-test tpattern-refused-future-in-an-imperative
  "<fail>"
  ((cat clause)
   (tpattern ((:st :before :et)))
   (mood imperative)
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-refused-an-unknown-relation
  "<fail>"
  ((cat clause)
   (tpattern ((:et :sooner :st)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-refused-an-unknown-relation-and-a-tense
  "<fail>"
  ((cat clause)
   (tense past)
   (tpattern ((:et :sooner :st)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-refused-an-unknown-relation-in-the-process
  "<fail>"
  ((cat clause)
   (proc ((type material) (tpattern ((:et :sooner :st))) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-refused-an-unknown-time
  "<fail>"
  ((cat clause)
   (tpattern ((:et :before :rt7)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-refused-too-few-parentheses
  "<fail>"
  ((cat clause)
   (tpattern (:et :before :st))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-refused-two-aspects
  "<fail>"
  ((cat clause)
   (aspect process)
   (tpattern ((:et :before :st)))
   (proc ((type material) (aspect stative) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-refused-two-aspects-and-a-pattern-in-the-process
  "<fail>"
  ((cat clause)
   (aspect process)
   (proc ((type material)
          (aspect stative)
          (tpattern ((:rt0 :precedes :st) (:rt0 :during :et)))
          (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tpattern-ruth-reads-the-letter-a-stative-in-the-clause
  "Ruth reads the letter."
  ((cat clause)
   (aspect stative)
   (tpattern ((:st :during :et)))
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))
