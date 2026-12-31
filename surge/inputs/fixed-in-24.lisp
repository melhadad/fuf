;;; -*- Mode:Lisp; Syntax:Common-Lisp; Package: FUG5 -*-
;;; -----------------------------------------------------------------------
;;; File:         fixed-in-24.lisp
;;; Description:  Bugs of SURGE 2.2 that are fixed in SURGE 2.4
;;; Created:      31 Dec 2026
;;; Package:      FUG5
;;; -----------------------------------------------------------------------

(in-package "FUG5")

;; One entry for each bug: the input was right and the sentence was wrong.  The sentences in the
;; titles are those of 2.2, and the tests have the right ones.  surge24.lisp tests the same in many
;; more combinations, and doc/update.2.4.md describes what changed.
;; where in 2.2, before: why 2.2 said it.  The line numbers are those of the tag surge-2.2.
;; another way: how one could get the sentence in 2.2.  It still works, and is tested by
;;    ...-workaround.
;; An entry that ends in "(nothing to run)" has no test here: its input is refused now, or it is
;; tested in another file.
;; The names of the tests begin with fixed-, because surge24.lisp has some of the same names.


;;; ====================================================================================================
;;; ellipsis-negation: The second clause of a conjunction loses its negation, tense and modal
;;; in 2.4: The verb is left out only if both clauses have the same word, particle, tense, polarity, modality
;;;    and voice, and no adverb (code/types.lisp, same-verb). This is decided when all the rest is finished
;;;    (code/complex.lisp, ellipsis).
;;; where in 2.2: code/complex.lisp:214 (def-conj ellipsis)
;;; before: verb-ellipsis compares only the lex of the two verbs. When it is the same, the second verb group
;;;    is gapped with everything in it.
;;; another way: (verbal-ellipsis no) next to (complex conjunction).

(def-test fixed-ellipsis-negation
  "Ruth opened the letter and Peter did not open the door."
  ((cat clause)
   (formality formal)
   (complex conjunction)
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (tense past)
                (polarity negative)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
                         (affected ((cat common) (lex "door"))))))))))

(def-test fixed-ellipsis-negation-future
  "Ruth opened the letter and Peter will open the door."
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (tense future)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
                         (affected ((cat common) (lex "door"))))))))))

(def-test fixed-ellipsis-negation-adverb
  "Ruth opened the letter and Peter never opened the door."
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper) (gender feminine) (lex "Ruth") (index ((concept ruth)))))
                         (affected ((cat common) (lex "letter") (index ((concept letter))))))))
               ((cat clause)
                (tense past)
                (adverb ((lex "never")))
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper) (gender masculine) (lex "Peter") (index ((concept peter)))))
                         (affected ((cat common) (lex "door") (index ((concept door))))))))))))

(def-test fixed-ellipsis-negation-voice
  "Ruth opened the letter and the door was opened by Peter."
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper) (gender feminine) (lex "Ruth") (index ((concept ruth)))))
                         (affected ((cat common) (lex "letter") (index ((concept letter))))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (voice passive) (lex "open")))
                (partic ((agent ((cat proper) (gender masculine) (lex "Peter") (index ((concept peter)))))
                         (affected ((cat common) (lex "door") (index ((concept door))))))))))))

(def-test fixed-ellipsis-negation-workaround
  "Ruth opened the letter and Peter did not open the door."
  ((cat clause)
   (formality formal)
   (complex conjunction)
   (verbal-ellipsis no)
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (tense past)
                (polarity negative)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
                         (affected ((cat common) (lex "door"))))))))))


;;; ====================================================================================================
;;; passive-agent-index: A passive loses its agent when a pronoun or another clause shares its index
;;; in 2.4: The by-phrase is made before the constituents are unified (code/voice.lisp, alt agentless-scoped),
;;;    and a pronoun waits for the index that it shares (code/np.lisp, alt pronoun-gender-when).
;;; where in 2.2: code/voice.lisp:273 (by-obj in the passive), code/np.lisp:149 (np-propagate)
;;; before: The pronoun that shares the index is completed before the agent, as neuter, and writes that gender
;;;    into the shared index. The agent then does not unify, and SURGE backtracks to a passive without agent.
;;;    A pronoun as agent stays, but as a subject: "by he". In the active the subject comes first and all is
;;;    well.
;;; another way: The gender (and number and person, if stated) in the index too: (index ((gender feminine))).

(def-test fixed-passive-agent-index
  "The letter was opened by Ruth because she was tired."
  ((cat clause)
   (tense past)
   (proc ((type material) (voice passive) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (circum ((reason ((cat clause)
                     (mood bound-adverbial)
                     (tense past)
                     (proc ((type ascriptive)))
                     (partic ((carrier ((cat personal-pronoun) (index {^5 partic agent index})))
                              (attribute ((cat ap) (lex "tired")))))))))))

(def-test fixed-passive-agent-index-pronoun
  "The letter was opened by him to please Ruth."
  ((cat clause)
   (tense past)
   (proc ((type material) (voice passive) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (gender masculine))) (affected ((cat common) (lex "letter")))))
   (circum ((purpose ((cat clause)
                      (mood to-infinitive)
                      (binder none)
                      (controlled {^ partic processor})
                      (proc ((type mental) (lex "please")))
                      (partic ((processor ((index {^5 partic agent index})))
                               (phenomenon ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))))))

(def-test fixed-passive-agent-index-first-person
  "The letter was opened by me because I was tired."
  ((cat clause)
   (tense past)
   (proc ((type material) (voice passive) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (person first))) (affected ((cat common) (lex "letter")))))
   (circum ((reason ((cat clause)
                     (mood bound-adverbial)
                     (tense past)
                     (proc ((type ascriptive)))
                     (partic ((carrier ((cat personal-pronoun) (index {^5 partic agent index})))
                              (attribute ((cat ap) (lex "tired")))))))))))

(def-test fixed-passive-agent-index-workaround
  "The letter was opened by Ruth because she was tired."
  ((cat clause)
   (tense past)
   (proc ((type material) (voice passive) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth") (index ((gender feminine)))))
            (affected ((cat common) (lex "letter")))))
   (circum ((reason ((cat clause)
                     (mood bound-adverbial)
                     (tense past)
                     (proc ((type ascriptive)))
                     (partic ((carrier ((cat personal-pronoun) (index {^5 partic agent index})))
                              (attribute ((cat ap) (lex "tired")))))))))))


;;; ====================================================================================================
;;; wh-dative: Questions on "ask", "tell", "want" + somebody + clause put the person last
;;; in 2.4: Lexical processes keep the order of the statement, and verbal ones too, except in "To whom did
;;;    Peter tell the story?" With a recipient, as in "Who gave the book to Peter?", it is as in 2.2, unless
;;;    the input gives dative-move (code/voice.lisp, alts dative-move-question and recipient-embedded).
;;; where in 2.2: code/mood.lisp:49 (alt wh-dative-move)
;;; before: Every wh-question gets (dative-move no), which moves the second participant behind the clause as
;;;    if it were a recipient: "Who asked to open the letter to Peter?"

(def-test fixed-wh-dative
  "Who asked Peter to open the letter?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ lex-roles asker})
   (proc ((type lexical)
          (lex "ask")
          (subcat ((1 {^3 lex-roles asker}) (2 {^3 lex-roles asked}) (3 {^3 lex-roles event})))))
   (lex-roles ((asker ((animate yes)))
               (asked ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
               (event ((cat clause)
                       (mood to-infinitive)
                       (controlled {^ partic agent})
                       (proc ((type material) (lex "open")))
                       (partic ((agent ((index {^4 asked index})))
                                (affected ((cat common) (lex "letter")))))))))))

(def-test fixed-wh-dative-time
  "When did Ruth ask Peter to open the letter?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ circum time})
   (proc ((type lexical)
          (lex "ask")
          (subcat ((1 {^3 lex-roles asker}) (2 {^3 lex-roles asked}) (3 {^3 lex-roles event})))))
   (lex-roles ((asker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (asked ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
               (event ((cat clause)
                       (mood to-infinitive)
                       (controlled {^ partic agent})
                       (proc ((type material) (lex "open")))
                       (partic ((agent ((index {^4 asked index})))
                                (affected ((cat common) (lex "letter")))))))))))

(def-test fixed-wh-dative-tell
  "What did Peter tell Ruth?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic verbalization})
   (proc ((type verbal) (lex "tell")))
   (partic ((sayer ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (addressee ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (verbalization ((animate no)))))))


;;; ====================================================================================================
;;; ordinal-word: "The last two letters" comes out as "the first two letters"
;;; in 2.4: A word given for the ordinal is kept, with or without a cardinal (code/determiner.lisp).
;;; where in 2.2: code/determiner.lisp:334 (ordinal): (value ((alt (1 + last <>))))
;;; before: With a cardinal present, value is chosen from 1, +, last although the ordinal is given as a word;
;;;    the first choice, 1, wins and the word is lost.
;;; another way: (ordinal ((value last))); (ordinal ((value +))) for next.

(def-test fixed-ordinal-word
  "The last two letters."
  ((cat common) (lex "letter") (number plural) (ordinal ((lex "last"))) (cardinal ((value 2)))))

(def-test fixed-ordinal-word-workaround
  "The last two letters."
  ((cat common) (lex "letter") (number plural) (ordinal ((value last))) (cardinal ((value 2)))))


;;; ====================================================================================================
;;; singular-team: "Utah it is has won" for "Utah Jazz has won"
;;; in 2.4: The determiner is asked for in the plural only (code/nba.lisp, alt team-number).
;;; where in 2.2: code/nba.lisp:25 (def-conj team-name), code/np.lisp:525 (compound-proper-determiner)
;;; before: With a franchise, team-name wants ({^ determiner} any), but a singular compound-proper has
;;;    (determiner none). SURGE then takes the branch for a home without a franchise, the franchise never gets
;;;    its category, and a constituent without a category becomes a clause: "it is".
;;; another way: (cat noun) in the franchise.

(def-test fixed-singular-team
  "Utah Jazz has won."
  ((cat clause)
   (tense present-perfect)
   (proc ((type material) (lex "win")))
   (partic ((agent ((cat compound-proper)
                    (head ((cat team-name) (home ((lex "Utah"))) (franchise ((lex "Jazz")))))))))))

(def-test fixed-singular-team-workaround
  "Utah Jazz has won."
  ((cat clause)
   (tense present-perfect)
   (proc ((type material) (lex "win")))
   (partic ((agent ((cat compound-proper)
                    (head ((cat team-name) (home ((lex "Utah"))) (franchise ((cat noun) (lex "Jazz")))))))))))


;;; ====================================================================================================
;;; conjoined-dates: Two dates, measures or adverbs joined by a conjunction are not said
;;; in 2.4: The three categories were added.
;;; where in 2.2: code/complex.lisp:114 (complex-populate-common) and :245 (constituent-cat)
;;; before: Both alternations list the categories that can be joined, and these three are missing. Two dates
;;;    give only a period, without a warning.
;;; another way: Names of days as (cat proper) in a conjunction with (cat np).

(def-test fixed-conjoined-dates
  "Monday or Tuesday."
  ((cat date)
   (complex conjunction)
   (conjunction ((lex "or")))
   (distinct ~(((day-name ((lex "Monday")))) ((day-name ((lex "Tuesday"))))))))

(def-test fixed-conjoined-dates-measure
  "Two dollars and three cents."
  ((cat measure)
   (complex conjunction)
   (distinct ~(((quantity ((value 2))) (unit ((lex "dollar"))))
               ((quantity ((value 3))) (unit ((lex "cent"))))))))

(def-test fixed-conjoined-dates-adverb
  "Ruth opened the letter slowly and carefully."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (circum ((manner ((cat adv)
                     (complex conjunction)
                     (position end)
                     (distinct ~(((lex "slowly")) ((lex "carefully"))))))))))

(def-test fixed-conjoined-dates-workaround
  "Monday or Tuesday."
  ((cat np)
   (complex conjunction)
   (conjunction ((lex "or")))
   (distinct ~(((cat proper) (lex "Monday")) ((cat proper) (lex "Tuesday"))))))


;;; ====================================================================================================
;;; object-clause-mood: An object clause without a mood becomes an infinitive and loses its subject
;;; in 2.4: "That", when the clause has a tense or a subject of its own; otherwise an infinitive
;;;    (code/clause.lisp, alt open-mood). The same for clauses that are subjects and attributes.
;;; where in 2.2: code/clause.lisp:296 (object-subcat) and :272 (subject-subcat)
;;; before: The alternation tries infinitive first, and nothing in the clause rules it out: "Peter believes to
;;;    win."
;;; another way: (mood bound-nominal) in the clause, or (object-clause that) in proc.

(def-test fixed-object-clause-mood
  "Peter believes that Ruth won."
  ((cat clause)
   (proc ((type mental) (lex "believe")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (proc ((type material) (effective no) (lex "win")))
                         (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))))))

(def-test fixed-object-clause-mood-workaround
  "Peter believes that Ruth won."
  ((cat clause)
   (proc ((type mental) (lex "believe")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood bound-nominal)
                         (tense past)
                         (proc ((type material) (effective no) (lex "win")))
                         (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))))))


;;; ====================================================================================================
;;; question-adverb: Questions lose or misplace the adverb after have and be
;;; in 2.4: With have, be, a passive or a progressive the adverb stays in the verb group
;;;    (code/verb-group.lisp, alt adverb-interrogative).
;;; where in 2.2: code/verb-group.lisp:133 (adverb-interrogative); code/mood.lisp:264 (pattern of yes-no)
;;; before: Without a modal the adverb is gapped and copied to fronted-adverb. The yes-no pattern has no
;;;    fronted-adverb, so the word is lost; the wh pattern puts it before the auxiliary.

(def-test fixed-question-adverb
  "Has Ruth already opened the letter?"
  ((cat clause)
   (mood yes-no)
   (tense present-perfect)
   (adverb ((lex "already")))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test fixed-question-adverb-wh
  "What has Ruth already opened?"
  ((cat clause)
   (mood wh)
   (scope {^ partic affected})
   (tense present-perfect)
   (adverb ((lex "already")))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((animate no)))))))


;;; ====================================================================================================
;;; conjunct-mood: Two that-clauses joined by "and" cannot be the object
;;; in 2.4: A conjunction without a mood takes it from its first conjunct, and each conjunct says its own
;;;    "that" (code/complex.lisp, alt conjunction-mood).
;;; where in 2.2: code/clause.lisp:307 (object-clause)
;;; before: The choice of the object clause looks at the mood of the object. A conjunction has its moods in
;;;    the conjuncts, so SURGE takes the first branch, an infinitive, and backtracks to the limit.
;;; another way: The mood and the binder on the conjunction only; the conjuncts have none.

(def-test fixed-conjunct-mood
  "Peter knows that Ruth opened the letter and that Bo read it."
  ((cat clause)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (complex conjunction)
                         (distinct ~(((cat clause)
                                      (mood bound-nominal)
                                      (tense past)
                                      (proc ((type material) (lex "open")))
                                      (partic ((agent ((cat proper)
                                                       (animate yes)
                                                       (gender feminine)
                                                       (lex "Ruth")))
                                               (affected ((cat common) (lex "letter"))))))
                                     ((cat clause)
                                      (mood bound-nominal)
                                      (tense past)
                                      (proc ((type material) (lex "read")))
                                      (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Bo")))
                                               (affected ((cat personal-pronoun) (gender neuter))))))))))))))

(def-test fixed-conjunct-mood-workaround
  "Peter knows that Ruth opened the letter and Bo read it."
  ((cat clause)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (complex conjunction)
                         (mood bound-nominal)
                         (distinct ~(((cat clause)
                                      (tense past)
                                      (proc ((type material) (lex "open")))
                                      (partic ((agent ((cat proper)
                                                       (animate yes)
                                                       (gender feminine)
                                                       (lex "Ruth")))
                                               (affected ((cat common) (lex "letter"))))))
                                     ((cat clause)
                                      (tense past)
                                      (proc ((type material) (lex "read")))
                                      (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Bo")))
                                               (affected ((cat personal-pronoun) (gender neuter))))))))))))))


;;; ====================================================================================================
;;; modal-progressive: A modal cannot be combined with the progressive
;;; in 2.4: Every tense says which verb comes first (first-verb), and after a modal that verb is a root
;;;    (code/verb-group.lisp, alt verb-after-modal).
;;; where in 2.2: code/verb-group.lisp:250-300 (progressive tenses), :745-800 (modals)
;;; before: The progressive tenses do not say which verb comes first (first-verb), so be keeps its finite form
;;;    after the modal: "Ruth must is sleeping."
;;; another way: (epistemic-modality "must be") with (lex "sleeping").

(def-test fixed-modal-progressive
  "Ruth must be sleeping."
  ((cat clause)
   (tense present-progressive)
   (epistemic-modality inference)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test fixed-modal-progressive-past
  "Ruth must have been sleeping."
  ((cat clause)
   (tense past-progressive)
   (epistemic-modality inference)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test fixed-modal-progressive-workaround
  "Ruth must be sleeping."
  ((cat clause)
   (epistemic-modality "must be")
   (proc ((type material) (effective no) (lex "sleeping")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))


;;; ====================================================================================================
;;; modal-past: "Could have" with (tense past) breaks the clause
;;; in 2.4: After a modal the past is said with have, for all modals and tenses: must have slept, may have
;;;    been sleeping (code/verb-group.lisp, alt verb-after-modal).
;;; where in 2.2: code/verb-group.lisp:781 (aux ((lex "could have")))
;;; before: The auxiliary of possible + past has no cat, and the past has no (verb-aspect root): "Ruth it is
;;;    opens the letter."
;;; another way: (tense present-perfect) with (epistemic-modality "could").

(def-test fixed-modal-past
  "Ruth could have opened the letter."
  ((cat clause)
   (tense past)
   (epistemic-modality possible)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test fixed-modal-past-must
  "Ruth must have slept."
  ((cat clause)
   (tense past)
   (epistemic-modality inference)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test fixed-modal-past-workaround
  "Ruth could have opened the letter."
  ((cat clause)
   (tense present-perfect)
   (epistemic-modality "could")
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))


;;; ====================================================================================================
;;; question-not: Negative questions put "not" before the subject
;;; in 2.4: Contractions are the default, and there "not" is in its place: "Didn't Ruth open the letter?" With
;;;    (formality formal) it is still "Did not Ruth open the letter?", on purpose.
;;; where in 2.2: code/mood.lisp:264 and :281 (patterns of yes-no and wh)
;;; before: fronted-not comes right after fronted-aux. That is right for "didn't", but not for "did not":
;;;    "What did not Ruth open?"
;;; another way: Yes-no questions in simple tenses: (adverb ((lex "not"))) instead of (polarity negative).

(def-test fixed-question-not
  "Didn't Ruth open the letter?"
  ((cat clause)
   (mood yes-no)
   (tense past)
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test fixed-question-not-wh
  "What didn't Ruth open?"
  ((cat clause)
   (mood wh)
   (scope {^ partic affected})
   (tense past)
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((animate no)))))))

(def-test fixed-question-not-workaround
  "Did Ruth not open the letter?"
  ((cat clause)
   (mood yes-no)
   (tense past)
   (adverb ((lex "not")))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))


;;; ====================================================================================================
;;; wh-noun-attribute: A question about a noun as attribute asks "How"
;;; in 2.4: What for a noun phrase, how for all other categories; a question-pronoun in the input is kept
;;;    (code/transitivity.lisp, alt attribute-question).
;;; where in 2.2: code/transitivity.lisp:217 (ascriptive-mode)
;;; before: (question-pronoun ((lex "how"))) is set for every attribute, which is right for adjectives only:
;;;    "How did Ruth become?"
;;; another way: With be: (mode equative), scope on identifier with (question-pronoun ((lex "what"))). None
;;;    for become.

(def-test fixed-wh-noun-attribute
  "What did Ruth become?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic attribute})
   (proc ((type ascriptive) (lex "become")))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat common) (definite no) (lex "nurse")))))))

(def-test fixed-wh-noun-attribute-be-workaround
  "What was Ruth?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic identifier})
   (proc ((type ascriptive) (mode equative)))
   (partic ((identified ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (identifier ((animate no) (question-pronoun ((lex "what")))))))))


;;; ====================================================================================================
;;; addressee: "Tell" with addressee and verbalization has the wrong order
;;; in 2.4: The addressee comes before the verbalization. As a prepositional phrase it follows a noun phrase
;;;    and precedes a clause: "Peter said a word to Ruth." Questions and relative clauses about the addressee
;;;    say "to whom" (code/transitivity.lisp, alt verbalization-addressee).
;;; where in 2.2: code/transitivity.lisp:113 (verbal process)
;;; before: verbalization becomes the first object and addressee the second: "Peter told a story Ruth." The
;;;    code is marked UNTESTED.
;;; another way: (type composite) (relation-type possessive) with agent, affected and possessed.

(def-test fixed-addressee
  "Peter told Ruth a story."
  ((cat clause)
   (tense past)
   (proc ((type verbal) (lex "tell")))
   (partic ((sayer ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (addressee ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (verbalization ((cat common) (definite no) (lex "story")))))))

(def-test fixed-addressee-workaround
  "Peter told Ruth a story."
  ((cat clause)
   (tense past)
   (proc ((type composite) (relation-type possessive) (lex "tell")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (possessed ((cat common) (definite no) (lex "story")))))))


;;; ====================================================================================================
;;; conjunction-number: "Ruth and Peter is tired"
;;; in 2.4: Plural with "and". With "or", "nor" and "but" the last conjunct decides; with "as well as",
;;;    "rather than" and "but not" the first (code/types.lisp, deciding-conjunct; code/complex.lisp, alt
;;;    complex-number). (number ...) in the input overrides it.
;;; where in 2.2: code/complex.lisp:167 (def-alt list)
;;; before: (number plural) is commented out for two conjuncts, and always set for three or more, even with
;;;    "or".
;;; another way: (number plural) or (number singular) on the conjunction (not possible for three or more with
;;;    "or").

(def-test fixed-conjunction-number
  "Ruth and Peter are tired."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common)
                      (complex conjunction)
                      (distinct ~(((cat proper) (animate yes) (gender feminine) (lex "Ruth"))
                                  ((cat proper) (animate yes) (gender masculine) (lex "Peter"))))))
            (attribute ((cat ap) (lex "tired")))))))

(def-test fixed-conjunction-number-or
  "Ruth, Peter or Anna is tired."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common)
                      (complex conjunction)
                      (conjunction ((lex "or")))
                      (distinct ~(((cat proper) (animate yes) (gender feminine) (lex "Ruth"))
                                  ((cat proper) (animate yes) (gender masculine) (lex "Peter"))
                                  ((cat proper) (lex "Anna"))))))
            (attribute ((cat ap) (lex "tired")))))))

(def-test fixed-conjunction-number-or-plural
  "Ruth or the sisters are tired."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat np)
                      (complex conjunction)
                      (conjunction ((lex "or")))
                      (distinct ~(((cat proper) (lex "Ruth") (gender feminine) (animate yes))
                                  ((cat common) (lex "sister") (number plural) (animate yes))))))
            (attribute ((cat ap) (lex "tired")))))))

(def-test fixed-conjunction-number-workaround
  "Ruth and Peter are tired."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common)
                      (complex conjunction)
                      (number plural)
                      (distinct ~(((cat proper) (animate yes) (gender feminine) (lex "Ruth"))
                                  ((cat proper) (animate yes) (gender masculine) (lex "Peter"))))))
            (attribute ((cat ap) (lex "tired")))))))


;;; ====================================================================================================
;;; partitive-number: "Two of the nurses is tired"
;;; in 2.4: The partitive has the number of its part; after a fraction or a percentage that of the whole.
;;;    (number ...) in the input overrides it (code/np.lisp, alt partitive-number).
;;; where in 2.2: code/np.lisp:57 (def-conj partitive)
;;; before: The number of the part is not passed up to the partitive.
;;; another way: (number plural) on the partitive.

(def-test fixed-partitive-number
  "Two of the nurses are tired."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat partitive)
                      (part ((value 2) (digit no)))
                      (part-of ((cat common) (number plural) (lex "nurse")))))
            (attribute ((cat ap) (lex "tired")))))))

(def-test fixed-partitive-number-workaround
  "Two of the nurses are tired."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat partitive)
                      (number plural)
                      (part ((value 2) (digit no)))
                      (part-of ((cat common) (number plural) (lex "nurse")))))
            (attribute ((cat ap) (lex "tired")))))))


;;; ====================================================================================================
;;; measure-number: "20 points was scored by Peter"
;;; in 2.4: The measure has the number of its quantity, unless the input gives one (code/np.lisp, alt
;;;    measure-number).
;;; where in 2.2: code/np.lisp:114 (measure-unit-number)
;;; before: The unit gets its number from the quantity, but the measure itself has none and counts as singular
;;;    for the verb.
;;; another way: (number plural) on the measure.

(def-test fixed-measure-number
  "20 points were scored by Peter."
  ((cat clause)
   (tense past)
   (proc ((type material) (effect-type creative) (voice passive) (lex "score")))
   (partic ((agent ((cat proper) (animate yes) (lex "Peter")))
            (created ((cat measure) (quantity ((value 20))) (unit ((lex "point")))))))))

(def-test fixed-measure-number-workaround
  "20 points were scored by Peter."
  ((cat clause)
   (tense past)
   (proc ((type material) (effect-type creative) (voice passive) (lex "score")))
   (partic ((agent ((cat proper) (animate yes) (lex "Peter")))
            (created ((cat measure) (quantity ((value 20))) (unit ((lex "point"))) (number plural)))))))


;;; ====================================================================================================
;;; adverb-with-be: "Ruth always is tired"
;;; in 2.4: The adverb follows a finite be, except at the end of a relative clause: "the house where Ruth
;;;    currently is" (code/verb-group.lisp, alt be-notf).
;;; where in 2.2: code/verb-group.lisp:883 (notf-adverb-placement)
;;; before: In simple tenses the adverb goes before the verb, also when the verb is be.
;;; another way: On the attribute: (modifier ((cat adv) (lex "always"))).

(def-test fixed-adverb-with-be
  "Ruth is always tired."
  ((cat clause)
   (adverb ((lex "always")))
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat ap) (lex "tired")))))))

(def-test fixed-adverb-with-be-workaround
  "Ruth is always tired."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat ap) (lex "tired") (modifier ((cat adv) (lex "always")))))))))


;;; ====================================================================================================
;;; negative-non-finite: "Ruth tried to do not open the letter"
;;; in 2.4: Without a finite verb not comes first and there is no do (code/verb-group.lisp, alt
;;;    not-placement). In the imperative be takes do (alt imperative-be).
;;; where in 2.2: code/verb-group.lisp:831 (simple-polarity), with the comment "WORK ON NEGATION OF
;;;    NON-FINITE"
;;; before: Negation adds do in infinitives and participles as well, and leaves it out in imperatives of be
;;;    ("Be not happy.").
;;; another way: (binder ((lex "not"))) in the infinitive or participle clause.

(def-test fixed-negative-non-finite
  "Ruth tried not to open the letter."
  ((cat clause)
   (tense past)
   (proc ((type mental) (lex "try")))
   (partic ((processor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (phenomenon ((cat clause)
                         (mood to-infinitive)
                         (polarity negative)
                         (controlled {^ partic agent})
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((index {^4 processor index})))
                                  (affected ((cat common) (lex "letter")))))))))))

(def-test fixed-negative-non-finite-imperative
  "Do not be sad."
  ((cat clause)
   (formality formal)
   (mood imperative)
   (polarity negative)
   (proc ((type ascriptive)))
   (partic ((attribute ((cat ap) (lex "sad")))))))

(def-test fixed-negative-non-finite-participle
  "Not opening the letter, Ruth slept."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((co-event ((cat clause)
                       (position front)
                       (mood present-participle)
                       (polarity negative)
                       (controlled {^ partic agent})
                       (proc ((type material) (lex "open")))
                       (partic ((agent ((index {^5 partic agent index})))
                                (affected ((cat common) (lex "letter")))))))))))

(def-test fixed-negative-non-finite-subjunctive
  "Peter demanded that Ruth not open the letter."
  ((cat clause)
   (tense past)
   (proc ((type mental) (lex "demand") (object-clause that)))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood bound-nominal-subjunctive)
                         (polarity negative)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
                                  (affected ((cat common) (lex "letter")))))))))))

(def-test fixed-negative-non-finite-passive
  "Ruth tried not to be seen by Peter."
  ((cat clause)
   (tense past)
   (proc ((type mental) (lex "try")))
   (partic ((processor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (phenomenon ((cat clause)
                         (mood to-infinitive)
                         (polarity negative)
                         (controlled {^ partic affected})
                         (proc ((type material) (voice passive) (lex "see")))
                         (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
                                  (affected ((index {^4 processor index})))))))))))

(def-test fixed-negative-non-finite-workaround
  "Ruth tried not to open the letter."
  ((cat clause)
   (tense past)
   (proc ((type mental) (lex "try")))
   (partic ((processor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (phenomenon ((cat clause)
                         (mood to-infinitive)
                         (binder ((lex "not")))
                         (controlled {^ partic agent})
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((index {^4 processor index})))
                                  (affected ((cat common) (lex "letter")))))))))))


;;; ====================================================================================================
;;; a-an: "A hour", "a American nurse", "an university"
;;; in 2.4: By the sound of the next word, with the exceptions in lexicon.lisp. (a-an a) and (a-an an) work on
;;;    every word.
;;; where in 2.2: src/linearize3.lisp:98 (VOWEL) and :120 (PUNCTUATE, rule 0)
;;; before: an is chosen when the next word starts with a, e, i, o or u in lower case. Capitals, numbers (an
;;;    8) and words spelled unlike they sound are wrong. (a-an an) helps on nouns only, and "a" cannot be
;;;    forced.
;;; another way: (a-an an) on a noun.

(def-test fixed-a-an
  "An American nurse."
  ((cat common) (definite no) (lex "nurse") (describer ((lex "American")))))

(def-test fixed-a-an-hour
  "An hour."
  ((cat common) (definite no) (lex "hour")))

(def-test fixed-a-an-university
  "A university."
  ((cat common) (definite no) (lex "university")))

(def-test fixed-a-an-workaround
  "An hour."
  ((cat common) (definite no) (lex "hour") (a-an an)))


;;; ====================================================================================================
;;; for-who: "For who did Ruth wait?"
;;; in 2.4: Whom for a person and what for a thing (code/adverbial.lisp, alt person-asked); see whom-thing.
;;; where in 2.2: code/adverbial.lisp:723, :859, :878 (make-qrel opposition, behalf, accompaniment)
;;; before: The question pronoun is given as "who", although it always follows a preposition.
;;; another way: (question-pronoun ((lex "whom"))) on the role.

(def-test fixed-for-who
  "For whom did Ruth open the letter?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ circum behalf})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test fixed-for-who-workaround
  "For whom did Ruth open the letter?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ circum behalf})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (circum ((behalf ((question-pronoun ((lex "whom")))))))))


;;; ====================================================================================================
;;; participle-pronoun-subject: "Hers opening the letter surprised Peter"
;;; in 2.4: A new case, possessive-determiner, for her in place of hers (code/mood.lisp, code/types.lisp,
;;;    src/lexicon.lisp).
;;; where in 2.2: code/mood.lisp:173 (present-participle-subject)
;;; before: The subject gets (case possessive), which for a pronoun is hers, not her.

(def-test fixed-participle-pronoun-subject
  "Her opening the letter surprised Peter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "surprise") (subject-clause present-participle)))
   (partic ((agent ((cat clause)
                    (mood present-participle)
                    (proc ((type material) (lex "open")))
                    (partic ((agent ((cat personal-pronoun) (gender feminine) (animate yes)))
                             (affected ((cat common) (lex "letter")))))))
            (affected ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))))


;;; ====================================================================================================
;;; apposition-comma: No comma closes an apposition
;;; in 2.4: The second part has a comma too; the linearizer drops it before other punctuation
;;;    (code/complex.lisp).
;;; where in 2.2: code/complex.lisp:184 (apposition-restrictive)
;;; before: Only the first part gets a comma: "Ruth, my sister opened the letter."
;;; another way: (punctuation ((after ","))) on the second part.

(def-test fixed-apposition-comma
  "Ruth, my sister, opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common)
                    (complex apposition)
                    (restrictive no)
                    (distinct ~(((cat proper) (animate yes) (gender feminine) (lex "Ruth"))
                                ((cat common)
                                 (lex "sister")
                                 (possessor ((cat personal-pronoun) (person first))))))))
            (affected ((cat common) (lex "letter")))))))

(def-test fixed-apposition-comma-workaround
  "Ruth, my sister, opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common)
                    (complex apposition)
                    (restrictive no)
                    (distinct ~(((cat proper) (animate yes) (gender feminine) (lex "Ruth"))
                                ((cat common)
                                 (lex "sister")
                                 (possessor ((cat personal-pronoun) (person first)))
                                 (punctuation ((after ","))))))))
            (affected ((cat common) (lex "letter")))))))


;;; ====================================================================================================
;;; reflexive-gender: "He hurt itself"
;;; in 2.4: An object keeps the case that the input gives (code/clause.lisp, object-subcat), and the
;;;    morphology derives animate from the gender. (reflexive yes) in proc, as in 2.3, says "Ruth hurt
;;;    herself" without a pronoun in the input.
;;; where in 2.2: code/clause.lisp:298 (object-subcat) and src/linearize3.lisp:719 (MORPH-PRONOUN)
;;; before: The object gets (syntax ((case objective))), which does not unify with (case reflexive). SURGE
;;;    goes on without the features of the pronoun, and among them animate, which code/np.lisp:436 derives
;;;    from the gender. For the morphology a pronoun without animate is it.
;;; another way: (animate yes).

(def-test fixed-reflexive-gender
  "Peter hurt himself."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "hurt")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat personal-pronoun) (case reflexive) (gender masculine)))))))

(def-test fixed-reflexive-gender-workaround
  "Peter hurt himself."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "hurt")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat personal-pronoun) (case reflexive) (animate yes) (gender masculine)))))))


;;; ====================================================================================================
;;; possessor-qualifier: The 's is lost when the possessor has a qualifier: "the king of England car"
;;; in 2.4: As in 2.3, with append-after in the punctuation: "the king of the Netherlands' car" (code/np.lisp,
;;;    alt np-case).
;;; where in 2.2: code/np.lisp:709 (np-case)
;;; before: The 's belongs to the head noun. When a qualifier follows, the second branch of the alternation
;;;    leaves it out and puts nothing at the end of the phrase.
;;; another way: A phrase with of: "the car of the king of England".

(def-test fixed-possessor-qualifier
  "The king of England's car."
  ((cat common)
   (lex "car")
   (possessor ((cat common)
               (lex "king")
               (qualifier ((cat pp) (prep ((lex "of"))) (np ((cat proper) (lex "England")))))))))

(def-test fixed-possessor-qualifier-workaround
  "The car of the king of England."
  ((cat common)
   (lex "car")
   (qualifier ((cat pp)
               (prep ((lex "of")))
               (np ((cat common)
                    (lex "king")
                    (qualifier ((cat pp) (prep ((lex "of"))) (np ((cat proper) (lex "England")))))))))))


;;; ====================================================================================================
;;; multiplier-one: "Twice one price"
;;; in 2.4: A branch with (head-denotation quantity) and "the" (code/determiner.lisp, alt
;;;    article-det-definite).
;;; where in 2.2: code/determiner.lisp:255 (type multiplier) and :748 (article-det)
;;; before: For a singular countable noun the multiplier sets (head-denotation quantity) (:265), but the
;;;    article alternation (:751) has no branch for that. SURGE backtracks to quantifier-det, which says
;;;    "one". Giving (denotation quantity) does not help.
;;; another way: (countable no).

(def-test fixed-multiplier-one
  "Twice the price."
  ((cat common) (lex "price") (multiplier ((value 2)))))

(def-test fixed-multiplier-one-workaround
  "Twice the price."
  ((cat common) (lex "price") (countable no) (definite yes) (multiplier ((value 2)))))


;;; ====================================================================================================
;;; another: "An other letter" for "another letter"
;;; in 2.4: The linearizer joins the two words.
;;; where in 2.2: code/determiner.lisp:315 (status other)
;;; before: The indefinite article and other stay two words.
;;; another way: (definite no) (cardinal ((lex "another"))).

(def-test fixed-another
  "Another letter."
  ((cat common) (definite no) (status "other") (lex "letter")))

(def-test fixed-another-workaround
  "Another letter."
  ((cat common) (definite no) (cardinal ((lex "another"))) (lex "letter")))


;;; ====================================================================================================
;;; wh-duration: "For how long did Ruth sleep on Sundays?" runs out of backtracking
;;; in 2.4: The object of a displaced phrase is displaced too and needs no noun (code/gr-modular.lisp, alt
;;;    pp-gap), and a displaced adverbial takes no place among the others (code/adverbial.lisp,
;;;    make-map-circum).
;;; where in 2.2: code/adverbial.lisp:137 and :172 (make-map-pred-modif, make-map-circum);
;;;    code/gr-modular.lisp (cat pp)
;;; before: (scope {^ circum duration}) is enough in "For how long did Ruth sleep?", but with a second
;;;    adverbial the search does not end: the empty phrase still wants an object with a noun, and it takes a
;;;    place among the adverbials. Distance has the same problem; the other roles do not.
;;; another way: Give the role an empty measure: (duration ((cat pp) (np ((cat measure))))).

(def-test fixed-wh-duration
  "For how long did Ruth sleep in the kitchen?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ circum duration})
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "kitchen")))))))))

(def-test fixed-wh-duration-distance
  "How far did Ruth sleep with Peter?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ circum distance})
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((accompaniment ((cat pp) (prep ((lex "with"))) (np ((cat proper) (lex "Peter")))))))))

(def-test fixed-wh-duration-workaround
  "For how long did Ruth sleep in the kitchen?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ circum duration})
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((duration ((cat pp) (np ((cat measure)))))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "kitchen")))))))))


;;; ====================================================================================================
;;; final-clause-comma: A comma before a short final -ing clause
;;; in 2.4: No comma before a co-event with a binder and before a prepositional phrase. A participle on its
;;;    own keeps it: "Ruth sat in the garden, reading a letter" (code/adverbial.lisp, cat-co-event-disjunct).
;;;    (punctuation ((before ","))) asks for one. Test ofer is unchanged.
;;; where in 2.2: code/adverbial.lisp:646 (make-disjunct co-event)
;;; before: co-event is defined as a disjunct, and every disjunct at the end of a clause gets a comma.
;;; another way: (punctuation ((before none))) in the clause.

(def-test fixed-final-clause-comma
  "Ruth opened the letter without reading it."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (circum ((co-event ((cat clause)
                       (mood present-participle)
                       (binder ((lex "without")))
                       (controlled {^ partic agent})
                       (proc ((type material) (lex "read")))
                       (partic ((agent ((index {^5 partic agent index})))
                                (affected ((cat personal-pronoun) (gender neuter)))))))))))

(def-test fixed-final-clause-comma-workaround
  "Ruth opened the letter without reading it."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (circum ((co-event ((cat clause)
                       (mood present-participle)
                       (binder ((lex "without")))
                       (punctuation ((before none)))
                       (controlled {^ partic agent})
                       (proc ((type material) (lex "read")))
                       (partic ((agent ((index {^5 partic agent index})))
                                (affected ((cat personal-pronoun) (gender neuter)))))))))))


;;; ====================================================================================================
;;; pronoun-index: Pronouns miss the gender of what they refer to: "Ruth's nurse opened its letter"
;;; in 2.4: A pronoun that shares an index waits for its gender, number and person (code/np.lisp, alts
;;;    pronoun-gender-when and number-shared; code/determiner.lisp, possessive-det), and all kinds of noun
;;;    phrases write theirs (code/np.lisp, index-agreement; code/complex.lisp, alt complex-number).
;;; where in 2.2: code/np.lisp:149 (np-propagate) and :449 (gender of a pronoun); code/determiner.lisp:707
;;;    (possessive-det)
;;; before: The pronoun shares the index of another noun phrase. When that one is a participant of the clause,
;;;    it is unified before the pronoun and all is well. When it is deeper in the sentence, the pronoun comes
;;;    first, takes its defaults, neuter and singular, and writes them into the index. Conjunctions,
;;;    appositions, partitives and measures never write their number and gender into their index.
;;; another way: The gender and the number on the pronoun too.

(def-test fixed-pronoun-index
  "Ruth's nurse opened her letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common)
                    (lex "nurse")
                    (possessor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
            (affected ((cat common)
                       (lex "letter")
                       (possessor ((cat personal-pronoun) (index {^3 agent possessor index})))))))))

(def-test fixed-pronoun-index-relative
  "The letter that Ruth opened is on her table."
  ((cat clause)
   (proc ((type locative) (mode equative)))
   (partic ((located ((cat common)
                      (lex "letter")
                      (qualifier ((cat clause)
                                  (restrictive yes)
                                  (tense past)
                                  (scope {^ partic affected})
                                  (proc ((type material) (lex "open")))
                                  (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
                                           (affected ((cat common)))))))))
            (location ((cat pp)
                       (prep ((lex "on")))
                       (np ((cat common)
                            (lex "table")
                            (possessor ((cat personal-pronoun)
                                        (index {^4 located qualifier partic agent index})))))))))))

(def-test fixed-pronoun-index-conjunction
  "Ruth and Peter opened their letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common)
                    (complex conjunction)
                    (distinct ~(((cat proper) (lex "Ruth") (gender feminine) (animate yes))
                                ((cat proper) (lex "Peter") (gender masculine) (animate yes))))))
            (affected ((cat common)
                       (lex "letter")
                       (possessor ((cat personal-pronoun) (index {^3 agent index})))))))))

(def-test fixed-pronoun-index-apposition
  "Ruth, my sister, opened her letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common)
                    (complex apposition)
                    (restrictive no)
                    (distinct ~(((cat proper) (lex "Ruth") (gender feminine) (animate yes))
                                ((cat common)
                                 (lex "sister")
                                 (gender feminine)
                                 (animate yes)
                                 (possessor ((cat personal-pronoun) (person first))))))))
            (affected ((cat common)
                       (lex "letter")
                       (possessor ((cat personal-pronoun) (index {^3 agent index})))))))))

(def-test fixed-pronoun-index-partitive
  "Two of the nurses opened their letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat partitive)
                    (part ((value 2) (digit no)))
                    (part-of ((cat common) (lex "nurse") (number plural)))))
            (affected ((cat common)
                       (lex "letter")
                       (possessor ((cat personal-pronoun) (index {^3 agent index})))))))))

(def-test fixed-pronoun-index-workaround
  "Ruth's nurse opened her letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common)
                    (lex "nurse")
                    (possessor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
            (affected ((cat common)
                       (lex "letter")
                       (possessor ((cat personal-pronoun)
                                   (gender feminine)
                                   (index {^3 agent possessor index})))))))))


;;; ====================================================================================================
;;; pronoun-own: A pronoun with a number, person or gender of its own: "The team opened the letter for they"
;;; in 2.4: A pronoun shares only the features that it does not have itself, and never the index of a missing
;;;    role (code/np.lisp, pronoun-index).
;;; where in 2.2: code/np.lisp:149 (np-propagate); code/gr-modular.lisp:503
;;; before: The pronoun shares the whole index of what it refers to. If its own number, person or gender is
;;;    another one, or if the path leads to a role that the clause does not have, it does not unify as a
;;;    personal pronoun. SURGE then takes the last branch for pronouns, which leaves everything to the
;;;    linearizer, and there it has no case (they for them) or no animate (it for him).
;;; another way: A pronoun without an index.

(def-test fixed-pronoun-own-number
  "The team opened the letter for them."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common) (lex "team"))) (affected ((cat common) (lex "letter")))))
   (circum ((behalf ((cat pp)
                     (np ((cat personal-pronoun)
                          (index {^4 partic agent index})
                          (number plural)))))))))

(def-test fixed-pronoun-own-gender
  "Ruth opened the letter because Peter saw him."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (circum ((reason ((cat clause)
                     (tense past)
                     (proc ((type mental) (lex "see")))
                     (partic ((processor ((cat proper)
                                          (animate yes)
                                          (gender masculine)
                                          (lex "Peter")))
                              (phenomenon ((cat personal-pronoun)
                                           (index {^5 partic agent index})
                                           (gender masculine)))))))))))

(def-test fixed-pronoun-own-no-role
  "Ruth opened the letter for her."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (circum ((behalf ((cat pp)
                     (np ((cat personal-pronoun)
                          (index {^4 partic carrier index})
                          (animate yes)
                          (gender feminine)))))))))

(def-test fixed-pronoun-own-workaround
  "The team opened the letter for them."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common) (lex "team"))) (affected ((cat common) (lex "letter")))))
   (circum ((behalf ((cat pp)
                     (np ((cat personal-pronoun) (number plural)))))))))


;;; ====================================================================================================
;;; pronoun-neuter: (gender neuter) with (animate yes) says he: "He slept" for a dog
;;; in 2.4: The gender decides, whatever animate says (code/np.lisp, pronoun-gender), and check-gender knows
;;;    neuter.
;;; where in 2.2: src/linearize3.lisp:461 (check-gender); code/np.lisp:450 (pronoun-type)
;;; before: The grammar knows neuter only with (animate no), so it leaves the pronoun to the linearizer. There
;;;    the gender is called neutral; neuter is unknown and becomes masculine.
;;; another way: (animate no).

(def-test fixed-pronoun-neuter
  "It slept."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat personal-pronoun) (animate yes) (gender neuter)))))))

(def-test fixed-pronoun-neuter-workaround
  "It slept."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat personal-pronoun) (animate no) (gender neuter)))))))


;;; ====================================================================================================
;;; wh-preposition: Questions lose the preposition, or have another one than the input
;;; in 2.4: A question about a prepositional phrase has its preposition in front (code/mood.lisp, alt
;;;    question-preposition), and it is the one of the input (code/adverbial.lisp, make-qrel).
;;; where in 2.2: code/mood.lisp:309 (question-embedded) and :342 (question-embedded-prep);
;;;    code/adverbial.lisp:270 (make-disjunct)
;;; before: The preposition is said only if the role has (question-embedded yes). The participants of lexical
;;;    processes do not have it, nor the adverbials made with make-disjunct: matter, standard, perspective,
;;;    contrast, concession, exception, inclusion, substitution and co-event. The other adverbials do, but the
;;;    preposition of their role comes before the one in the input: "With who" for "Without whom".

(def-test fixed-wh-preposition
  "Without whom did Ruth sleep?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ circum accompaniment})
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((accompaniment ((accomp-polarity -)))))))

(def-test fixed-wh-preposition-lexical
  "On whom did Ruth depend?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ lex-roles influence})
   (proc ((type lexical)
          (lex "depend")
          (subcat ((1 {^3 lex-roles agent}) (2 {^3 lex-roles influence}) (2 ((cat pp) (prep ((lex "on")))))))))
   (lex-roles ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (influence ((cat pp) (np ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))))))

(def-test fixed-wh-preposition-concession
  "In spite of what did Ruth sleep?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ circum concession})
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((concession ((cat pp) (np ((cat common) (lex "letter")))))))))

(def-test fixed-wh-preposition-substitution
  "Instead of whom did Ruth sleep?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ circum substitution})
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((substitution ((cat pp) (np ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))))))


;;; ====================================================================================================
;;; circum-origin: An origin in circum is left out without a warning
;;; in 2.4: It is a sentence adjunct (code/adverbial.lisp, origin-circum).
;;; where in 2.2: code/adverbial.lisp:71 (circumstantials)
;;; before: origin is one of the roles of circum, but no rule makes an adverbial of it. Only the origin in
;;;    pred-modif is said.
;;; another way: origin in pred-modif; it cannot be moved to the front.

(def-test fixed-circum-origin
  "Ruth called Peter from Paris."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "call")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
   (circum ((origin ((cat pp) (np ((cat proper) (lex "Paris")))))))))

(def-test fixed-circum-origin-front
  "From Paris, Ruth called Peter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "call")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
   (circum ((origin ((cat pp) (position front) (np ((cat proper) (lex "Paris")))))))))

(def-test fixed-circum-origin-workaround
  "Ruth called Peter from Paris."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "call")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
   (pred-modif ((origin ((cat pp) (np ((cat proper) (lex "Paris")))))))))


;;; ====================================================================================================
;;; passive-agent-clause: A passive loses its agent when it is a clause
;;; in 2.4: Participles and embedded questions can be the agent (code/clause.lisp, by-obj-cat). A that-clause
;;;    and an infinitive cannot follow by: with them a passive does not unify any more, unless (agentless yes)
;;;    says that the agent is to be left out (code/voice.lisp, agentless2).
;;; where in 2.2: code/clause.lisp:364 (by-obj-cat)
;;; before: The object of by must be a noun phrase. With a clause SURGE goes back to the passive without an
;;;    agent and says "Peter was surprised."

(def-test fixed-passive-agent-clause
  "Peter was surprised by Ruth's opening the letter."
  ((cat clause)
   (tense past)
   (proc ((type mental) (voice passive) (lex "surprise")))
   (partic ((processor ((cat clause)
                        (mood present-participle)
                        (proc ((type material) (lex "open")))
                        (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
                                 (affected ((cat common) (lex "letter")))))))
            (phenomenon ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))))

(def-test fixed-passive-agent-clause-question
  "Peter was surprised by what Ruth opened."
  ((cat clause)
   (tense past)
   (proc ((type mental) (voice passive) (lex "surprise")))
   (partic ((processor ((cat clause)
                        (mood wh-nominal)
                        (tense past)
                        (scope {^ partic affected})
                        (proc ((type material) (lex "open")))
                        (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
                                 (affected ((cat np)))))))
            (phenomenon ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))))


;;; ====================================================================================================
;;; passive-agentless: No question about a passive with an agent that is not to be said
;;; in 2.4: Only an agent that is asked about has to be said (code/voice.lisp, alt agentless-scoped).
;;; where in 2.2: code/voice.lisp:399 (agentless2)
;;; before: The branch for (agentless yes) has (scoped no). This is meant for the agent, which must be said
;;;    when it is asked about, but it excludes all questions and relative clauses.
;;; another way: Leave the agent out of the input.

(def-test fixed-passive-agentless
  "What was opened?"
  ((cat clause)
   (mood wh)
   (scope {^ partic affected})
   (tense past)
   (proc ((type material) (voice passive) (lex "open")))
   (partic ((agent ((cat proper) (gender feminine) (animate yes) (lex "Ruth")))
            (affected ((cat common) (lex "letter") (animate no)))))
   (agentless yes)))

(def-test fixed-passive-agentless-relative
  "The letter that was opened."
  ((cat common)
   (lex "letter")
   (qualifier ((cat clause)
               (mood relative)
               (tense past)
               (scope {^ partic affected})
               (proc ((type material) (voice passive) (lex "open")))
               (partic ((agent ((cat proper) (gender feminine) (animate yes) (lex "Ruth")))
                        (affected ((animate no)))))
               (agentless yes)))))

(def-test fixed-passive-agentless-workaround
  "What was opened?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (voice passive) (lex "open")))
   (partic ((affected ((cat common) (lex "letter") (animate no)))))))


;;; ====================================================================================================
;;; wh-recipient: No question with the recipient before the object: "Who gave Peter the book?"
;;; in 2.4: dative-move in the input is kept, and "to whom" is only for a recipient that is not the subject
;;;    (code/voice.lisp, alts dative-move-question and recipient-embedded).
;;; where in 2.2: code/mood.lisp:50 (alt wh-dative-move)
;;; before: Every wh-question has (dative-move no). So the recipient always comes last with to, and it cannot
;;;    be the subject of a passive. A relative clause about it has "to whom" even then: "The man to whom was
;;;    given the book by Ruth."

(def-test fixed-wh-recipient
  "Who gave Peter the book?"
  ((cat clause)
   (tense past)
   (mood wh)
   (scope {^ partic agent})
   (dative-move yes)
   (proc ((type composite) (relation-type possessive) (lex "give")))
   (partic ((agent ((animate yes)))
            (affected ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (possessor {^ affected})
            (possessed ((cat common) (lex "book")))))))

(def-test fixed-wh-recipient-passive
  "Who was given the book by Ruth?"
  ((cat clause)
   (tense past)
   (mood wh)
   (scope {^ partic affected})
   (dative-move yes)
   (agentless no)
   (proc ((type composite) (relation-type possessive) (lex "give") (voice passive)))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((animate yes)))
            (possessor {^ affected})
            (possessed ((cat common) (lex "book")))))))

(def-test fixed-wh-recipient-relative
  "The man who was given the book by Ruth."
  ((cat common)
   (lex "man")
   (animate yes)
   (qualifier ((cat clause)
               (tense past)
               (scope {^ partic affected})
               (agentless no)
               (proc ((type composite) (relation-type possessive) (lex "give") (voice passive)))
               (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
                        (affected ((animate yes)))
                        (possessor {^ affected})
                        (possessed ((cat common) (lex "book")))))))))


;;; ====================================================================================================
;;; wh-passive-agent-index: No question about the agent of a passive when a pronoun refers to it
;;; in 2.4: The by-phrase is made at once when the agent is asked about (code/voice.lisp, alt
;;;    agentless-scoped; code/types.lisp, by-obj-scoped).
;;; where in 2.2: code/voice.lisp:378 (agentless2)
;;; before: The choice between a by-phrase and no agent waits for the category of by-obj. As in
;;;    passive-agent-index the pronoun is completed before that and writes its defaults into the shared index.

(def-test fixed-wh-passive-agent-index
  "By whom was her letter opened?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic agent})
   (proc ((type material) (voice passive) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common)
                       (lex "letter")
                       (possessor ((cat personal-pronoun) (index {^3 agent index})))))))))

(def-test fixed-wh-passive-agent-index-reason
  "By whom was the letter opened because she was tired?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic agent})
   (proc ((type material) (voice passive) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (circum ((reason ((cat clause)
                     (mood bound-adverbial)
                     (tense past)
                     (proc ((type ascriptive)))
                     (partic ((carrier ((cat personal-pronoun) (index {^5 partic agent index})))
                              (attribute ((cat ap) (lex "tired")))))))))))


;;; ====================================================================================================
;;; wh-empty-noun: What is asked about needs a noun or a name
;;; in 2.4: A displaced noun phrase without a head gets none (code/np.lisp, alts np-head and proper-name).
;;; where in 2.2: code/np.lisp:315 (np-type, common) and :501 (proper-type)
;;; before: The question replaces the noun phrase, but the phrase is still completed, and its head must have a
;;;    lex. So ((cat common) (animate no)) cannot be under scope.
;;; another way: No category: ((animate no)).

(def-test fixed-wh-empty-noun
  "What did Ruth open?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (animate no)))))))

(def-test fixed-wh-empty-noun-name
  "Whom did Ruth see?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "see")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat proper) (animate yes)))))))

(def-test fixed-wh-empty-noun-workaround
  "What did Ruth open?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth"))) (affected ((animate no)))))))


;;; ====================================================================================================
;;; relative-adverbial: Relative clauses about adverbials: "the plan about about which Ruth slept"
;;; in 2.4: The adverbial keeps its category (code/mood.lisp, alt simple-relative-scoper) and the preposition
;;;    of the input. Where and when stand for in, at and on (code/adverbial.lisp, make-qrel).
;;; where in 2.2: code/mood.lisp:381 ((cat simple-np)); code/adverbial.lisp:316 (make-qrel) and its calls
;;; before: A simple relative clause makes a noun phrase of what it is about. A time can be one, but a
;;;    location or a manner cannot, and the search runs out of backtracking. Purpose and means have no
;;;    relative-marker and say "that". Matter has "about which" as its marker and gets the preposition a
;;;    second time. Where and when also replace near and after.

(def-test fixed-relative-adverbial
  "The garden where Ruth slept."
  ((cat common)
   (lex "garden")
   (qualifier ((cat clause)
               (mood relative)
               (tense past)
               (scope {^ circum location})
               (proc ((type material) (effective no) (lex "sleep")))
               (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))))

(def-test fixed-relative-adverbial-matter
  "The plan about which Ruth slept."
  ((cat common)
   (lex "plan")
   (qualifier ((cat clause)
               (mood relative)
               (tense past)
               (scope {^ pred-modif matter})
               (proc ((type material) (effective no) (lex "sleep")))
               (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
               (pred-modif ((matter ((animate no)))))))))

(def-test fixed-relative-adverbial-purpose
  "The purpose for which Ruth slept."
  ((cat common)
   (lex "purpose")
   (qualifier ((cat clause)
               (mood relative)
               (tense past)
               (scope {^ circum purpose})
               (proc ((type material) (effective no) (lex "sleep")))
               (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
               (circum ((purpose ((animate no)))))))))

(def-test fixed-relative-adverbial-manner
  "The way in which Ruth slept."
  ((cat common)
   (lex "way")
   (qualifier ((cat clause)
               (mood relative)
               (tense past)
               (scope {^ circum manner})
               (proc ((type material) (effective no) (lex "sleep")))
               (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
               (circum ((manner ((animate no)))))))))

(def-test fixed-relative-adverbial-near
  "The house near which Ruth slept."
  ((cat common)
   (lex "house")
   (qualifier ((cat clause)
               (restrictive yes)
               (tense past)
               (scope {^ circum location})
               (proc ((type material) (effective no) (lex "sleep")))
               (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
               (circum ((location ((cat pp)
                                   (prep ((lex "near")))
                                   (np ((cat common) (index {^6 semantics index})))))))))))


;;; ====================================================================================================
;;; conjoined-partitives: Partitives and addresses joined by a conjunction are garbage
;;; in 2.4: (complex none) in the three rules.
;;; where in 2.2: code/np.lisp:57 (partitive) and :32 (trivial-proper); code/special.lisp:20 (address)
;;; before: These rules do not say (complex none), so a conjunction of partitives is taken for one partitive,
;;;    which has no part and no noun.

(def-test fixed-conjoined-partitives
  "Two of the cats and one of the dogs are good."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat partitive)
                      (complex conjunction)
                      (distinct ~(((cat partitive)
                                   (part ((value 2) (digit no)))
                                   (part-of ((cat common) (number plural) (lex "cat"))))
                                  ((cat partitive)
                                   (part ((value 1) (digit no)))
                                   (part-of ((cat common) (number plural) (lex "dog"))))))))
            (attribute ((cat ap) (lex "good")))))))

(def-test fixed-conjoined-partitives-address
  "12 Main Street and 13 Main Street."
  ((cat address)
   (complex conjunction)
   (distinct ~(((num ((value 12))) (st-name ((lex "Main"))) (st-type ((lex "Street"))))
               ((num ((value 13))) (st-name ((lex "Main"))) (st-type ((lex "Street"))))))))


;;; ====================================================================================================
;;; wh-conjunction: What for people: "What opened the letter?" for Ruth and Peter
;;; in 2.4: Who if there is a person in it (code/mood.lisp, alt scope-person; code/types.lisp, person-inside).
;;; where in 2.2: code/mood.lisp:309 (question-embedded)
;;; before: The pronoun takes animate from the phrase that is asked about. A conjunction, an apposition and a
;;;    partitive have none themselves, only their parts have it, and the default is no.
;;; another way: (animate yes) on the whole phrase.

(def-test fixed-wh-conjunction
  "Who opened the letter?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic agent})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common)
                    (complex conjunction)
                    (distinct ~(((cat proper) (animate yes) (gender feminine) (lex "Ruth"))
                                ((cat proper) (animate yes) (gender masculine) (lex "Peter"))))))
            (affected ((cat common) (lex "letter")))))))

(def-test fixed-wh-conjunction-partitive
  "Whom did Ruth see?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "see")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat partitive)
                       (part ((value 2) (digit no)))
                       (part-of ((cat common) (animate yes) (lex "nurse") (number plural)))))))))

(def-test fixed-wh-conjunction-workaround
  "Who opened the letter?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic agent})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common)
                    (complex conjunction)
                    (animate yes)
                    (distinct ~(((cat proper) (animate yes) (gender feminine) (lex "Ruth"))
                                ((cat proper) (animate yes) (gender masculine) (lex "Peter"))))))
            (affected ((cat common) (lex "letter")))))))


;;; ====================================================================================================
;;; by-who: "By who was the letter opened?"
;;; in 2.4: The pronoun takes only the index (code/mood.lisp), and can have another person (code/np.lisp, alt
;;;    question-person).
;;; where in 2.2: code/mood.lisp:357 (question-embedded) and code/np.lisp:468 (question-pronoun)
;;; before: The question pronoun takes over the meaning of the phrase, with its describers and its person. But
;;;    it must be third person and have no describers, so it does not unify and loses its case. The same for
;;;    "Who did Ruth see?" when it is me.

(def-test fixed-by-who
  "By whom was the letter opened?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic agent})
   (proc ((type material) (voice passive) (lex "open")))
   (partic ((agent ((cat common) (lex "nurse") (animate yes) (describer ((lex "old")))))
            (affected ((cat common) (lex "letter")))))))

(def-test fixed-by-who-first-person
  "By whom was the letter opened?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic agent})
   (proc ((type material) (lex "open") (voice passive)))
   (partic ((agent ((cat personal-pronoun) (person first))) (affected ((cat common) (lex "letter")))))))

(def-test fixed-by-who-object
  "Whom did Ruth see?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "see")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat personal-pronoun) (person first)))))))


;;; ====================================================================================================
;;; whom-thing: Who and whom for things: "The cat with whom Ruth slept"
;;; in 2.4: The pronoun follows from animate (code/adverbial.lisp, alt person-asked). If nothing is known it
;;;    is whom in a question; in a relative clause the noun decides.
;;; where in 2.2: code/adverbial.lisp:723, :859 and :878 (make-qrel opposition, behalf, accompaniment)
;;; before: The pronouns are given as words. (animate no) in the phrase makes no difference.
;;; another way: (question-pronoun ((lex "what"))) or (relative-marker ((lex "which"))) in the role.

(def-test fixed-whom-thing
  "With what did Ruth sleep?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ circum accompaniment})
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((accompaniment ((animate no)))))))

(def-test fixed-whom-thing-relative
  "The cat with which Ruth slept."
  ((cat common)
   (lex "cat")
   (qualifier ((cat clause)
               (mood relative)
               (tense past)
               (scope {^ circum accompaniment})
               (proc ((type material) (effective no) (lex "sleep")))
               (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
               (circum ((accompaniment ((animate no)))))))))

(def-test fixed-whom-thing-workaround
  "With what did Ruth sleep?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ circum accompaniment})
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((accompaniment ((question-pronoun ((lex "what")))))))))


;;; ====================================================================================================
;;; whom-place: "To where did Ruth run?" for a nurse
;;; in 2.4: Whom for a person (code/adverbial.lisp, alt place-asked).
;;; where in 2.2: code/adverbial.lisp:440, :466, :490 and :504 (make-qrel origin, destination, direction,
;;;    path)
;;; before: The pronouns are given as words, where and which, also for a phrase with (animate yes).

(def-test fixed-whom-place
  "To whom did Ruth run?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ pred-modif destination})
   (proc ((type material) (effective no) (lex "run")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (pred-modif ((destination ((cat pp) (np ((cat common) (animate yes) (lex "nurse")))))))))

(def-test fixed-whom-place-relative
  "The nurse to whom Ruth ran."
  ((cat common)
   (animate yes)
   (lex "nurse")
   (qualifier ((cat clause)
               (restrictive yes)
               (tense past)
               (scope {^ pred-modif destination})
               (proc ((type material) (effective no) (lex "run")))
               (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
               (pred-modif ((destination ((cat pp)
                                          (np ((cat common) (animate yes) (index {^6 semantics index})))))))))))


;;; ====================================================================================================
;;; who-person: "Who am tired?"
;;; in 2.4: With who the verb is third person singular (code/clause.lisp, alt subject-verb-agreement).
;;; where in 2.2: code/clause.lisp:232 (person of the verb)
;;; before: The verb agrees with the subject that is asked about, I, not with who.

(def-test fixed-who-person
  "Who is tired?"
  ((cat clause)
   (formality formal)
   (mood wh)
   (scope {^ partic carrier})
   (proc ((type ascriptive)))
   (partic ((carrier ((cat personal-pronoun) (person first))) (attribute ((cat ap) (lex "tired")))))))


;;; ====================================================================================================
;;; relative-predicate: "The man who your father is"
;;; in 2.4: See code/mood.lisp, alt relative-marker-restrictive.
;;; where in 2.2: code/mood.lisp:392 (relative-marker-restrictive)
;;; before: Every person gets who. For what somebody is, an attribute or an identifier, it should be that.

(def-test fixed-relative-predicate
  "The man that your father is."
  ((cat common)
   (lex "man")
   (animate yes)
   (qualifier ((cat clause)
               (restrictive yes)
               (scope {^ partic attribute})
               (proc ((type ascriptive)))
               (partic ((carrier ((cat common)
                                  (lex "father")
                                  (animate yes)
                                  (possessor ((cat personal-pronoun) (person second)))))
                        (attribute ((cat common) (animate yes)))))))))


;;; ====================================================================================================
;;; passive-clause-object: The agent of a passive comes after the clause: "persuaded that Dan won by Ruth"
;;; in 2.4: The by-phrase comes before a clause (code/clause.lisp, clause-pattern).
;;; where in 2.2: code/clause.lisp:246 (pattern)
;;; before: One order for all objects: the by-phrase is always behind the object, also when this is a clause.

(def-test fixed-passive-clause-object
  "Peter was persuaded by Ruth that Dan won."
  ((cat clause)
   (tense past)
   (proc ((type lexical)
          (voice passive)
          (lex "persuade")
          (subcat ((1 {^3 lex-roles agent}) (2 {^3 lex-roles person}) (3 {^3 lex-roles event})))))
   (lex-roles ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (person ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
               (event ((cat clause)
                       (mood bound-nominal)
                       (tense past)
                       (proc ((type material) (effective no) (lex "win")))
                       (partic ((agent ((cat proper) (lex "Dan")))))))))))

(def-test fixed-passive-clause-object-infinitive
  "Peter was asked by Ruth to open the letter."
  ((cat clause)
   (tense past)
   (proc ((type lexical)
          (voice passive)
          (lex "ask")
          (subcat ((1 {^3 lex-roles agent}) (2 {^3 lex-roles person}) (3 {^3 lex-roles event})))))
   (lex-roles ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (person ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
               (event ((cat clause)
                       (mood to-infinitive)
                       (controlled {^ partic agent})
                       (proc ((type material) (lex "open")))
                       (partic ((agent ((index {^4 person index}))) (affected ((cat common) (lex "letter")))))))))))


;;; ====================================================================================================
;;; single-conjunct: A list with one plural noun phrase is singular
;;; in 2.4: It is plural.
;;; where in 2.2: code/complex.lisp:156 ((number {constituent number}))
;;; before: The path has no ^, so it starts at the top of the input, where there is no such constituent.

(def-test fixed-single-conjunct
  "The sisters are tired."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat np)
                      (complex conjunction)
                      (distinct ~(((cat common) (lex "sister") (number plural) (animate yes))))))
            (attribute ((cat ap) (lex "tired")))))))


;;; ====================================================================================================
;;; apposition-number: "I, Ruth is tired"
;;; in 2.4: The number and the person are those of its first part (code/complex.lisp, alt complex-number).
;;; where in 2.2: code/complex.lisp:151 (def-alt list)
;;; before: An apposition has no number and no person, so the verb is third person singular.

(def-test fixed-apposition-number
  "I, Ruth, am tired."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat np)
                      (complex apposition)
                      (restrictive no)
                      (distinct ~(((cat personal-pronoun) (person first) (number singular) (animate yes))
                                  ((cat proper) (lex "Ruth") (gender feminine) (animate yes))))))
            (attribute ((cat ap) (lex "tired")))))))

(def-test fixed-apposition-number-plural
  "The nurses, the sisters, are tired."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat np)
                      (complex apposition)
                      (restrictive no)
                      (distinct ~(((cat common) (lex "nurse") (number plural))
                                  ((cat common) (lex "sister") (number plural) (animate yes))))))
            (attribute ((cat ap) (lex "tired")))))))


;;; ====================================================================================================
;;; conjoined-questions: Two questions joined by "and" become "What did Ruth open the letter ..." or end in a period
;;; in 2.4: The conjuncts take the mood of the conjunction, and a conjunction without one that of its first
;;;    conjunct (code/complex.lisp, alts common-mood and question-mood).
;;; where in 2.2: code/complex.lisp:117 and :250 (mood of the conjuncts); src/linearize3.lisp:66
;;;    (call-linearizer)
;;; before: A conjunct without a mood takes the general one of the conjunction, interrogative, and that is
;;;    tried as wh first. And the linearizer writes a question mark only if the conjunction itself has a mood.
;;; another way: The mood in the conjunction and in every conjunct.

(def-test fixed-conjoined-questions
  "Did Ruth open the letter and did Peter close the door?"
  ((cat clause)
   (complex conjunction)
   (mood yes-no)
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (lex "close")))
                (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
                         (affected ((cat common) (lex "door"))))))))))

(def-test fixed-conjoined-questions-wh
  "What did Ruth open and what did Peter close?"
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (mood wh)
                (scope {^ partic affected})
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper) (gender feminine) (lex "Ruth") (index ((concept ruth)))))
                         (affected ((cat common) (lex "letter") (index ((concept letter))))))))
               ((cat clause)
                (mood wh)
                (scope {^ partic affected})
                (tense past)
                (proc ((type material) (lex "close")))
                (partic ((agent ((cat proper) (gender masculine) (lex "Peter") (index ((concept peter)))))
                         (affected ((cat common) (lex "door") (index ((concept door))))))))))))

(def-test fixed-conjoined-questions-workaround
  "Did Ruth open the letter and did Peter close the door?"
  ((cat clause)
   (complex conjunction)
   (mood yes-no)
   (distinct ~(((cat clause)
                (mood yes-no)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (mood yes-no)
                (tense past)
                (proc ((type material) (lex "close")))
                (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
                         (affected ((cat common) (lex "door"))))))))))


;;; ====================================================================================================
;;; modal-fact: "Ruth sleep" with (epistemic-modality fact)
;;; in 2.4: A fact has no modality (code/verb-group.lisp).
;;; where in 2.2: code/verb-group.lisp:754 (modality)
;;; before: It counts as a modality, so the tense is not simple and the verb gets no ending, as after must.
;;;    But nothing comes before it.

(def-test fixed-modal-fact
  "Ruth sleeps."
  ((cat clause)
   (epistemic-modality fact)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))


;;; ====================================================================================================
;;; adverbial-twice: An adverbial with a place in the input is said again: "On Monday Ruth opened it on Monday."
;;; in 2.4: The grammar places only the roles that have no place yet. A clause that has a role of circum in
;;;    two places, or a path to anything else, does not unify (code/types.lisp, place-in-clause and
;;;    legal-places; code/adverbial.lisp, THE PLACES OF ADVERBIALS).
;;; where in 2.2: code/adverbial.lisp:172 (make-map-circum), :137 (make-map-pred-modif)
;;; before: The grammar puts every role in the next place, also when a path in the input has put it in another
;;;    one: (front-adverbial-1 {^ circum time}). For the same reason two roles that are one constituent are
;;;    said twice, (frequency {^ time}). A path to something else is not refused either: (end-adverbial-1 {^
;;;    partic agent}) gives "Ruth opened the letter Ruth."
;;; another way: (position front) or (position end) in the role. They do not choose between two places at the
;;;    end.

(def-test fixed-adverbial-twice
  "On Monday, Ruth opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))
   (front-adverbial-1 {^ circum time})))

(def-test fixed-adverbial-twice-end
  "Ruth opened the letter on Monday."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))
   (end-adverbial-1 {^ circum time})))

(def-test fixed-adverbial-twice-roles
  "Ruth opened the letter on Monday."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))
            (frequency {^ time})))))

(def-test fixed-adverbial-twice-workaround
  "On Monday, Ruth opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday"))) (position front)))))))


;;; ====================================================================================================
;;; conjunction-adverbials: Two imperatives joined by "and" lose their adverbials
;;; in 2.4: Only the mood is optional (code/complex.lisp, mood-of-conjunction). When an adverbial cannot be
;;;    said, the conjunction does not unify.
;;; where in 2.2: code/complex.lisp:135 (complex-clause-adverbial)
;;; before: The adverbials of a conjunction of clauses are in one opt with its mood. When the mood is only in
;;;    common or in the conjuncts, the conjunction gets the default, declarative. That does not unify with
;;;    imperatives, and the opt leaves out the adverbials too. One adverbial that cannot be said also takes
;;;    the others with it.
;;; another way: (mood imperative) in the conjunction itself.

(def-test fixed-conjunction-adverbials
  "Tomorrow, take the hammer and hit the nail."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (common ((mood imperative)))
   (distinct ~(((proc ((type material) (lex "take")))
                (partic ((affected ((cat common) (lex "hammer"))))))
               ((proc ((type material) (lex "hit")))
                (partic ((affected ((cat common) (lex "nail"))))))))
   (circum ((time ((cat adv) (lex "tomorrow") (position front)))))))

(def-test fixed-conjunction-adverbials-end
  "Take the hammer and hit the nail tomorrow."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (common ((mood imperative)))
   (distinct ~(((proc ((type material) (lex "take")))
                (partic ((affected ((cat common) (lex "hammer"))))))
               ((proc ((type material) (lex "hit")))
                (partic ((affected ((cat common) (lex "nail"))))))))
   (circum ((time ((cat adv) (lex "tomorrow")))))))

(def-test fixed-conjunction-adverbials-workaround
  "Tomorrow, take the hammer and hit the nail."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (mood imperative)
   (distinct ~(((proc ((type material) (lex "take")))
                (partic ((affected ((cat common) (lex "hammer"))))))
               ((proc ((type material) (lex "hit")))
                (partic ((affected ((cat common) (lex "nail"))))))))
   (circum ((time ((cat adv) (lex "tomorrow") (position front)))))))


;;; ====================================================================================================
;;; relater-adverbials: "However" with two adverbials: no sentence
;;; in 2.4: The relaters are placed first, and in the second place if the input has something in the first one
;;;    (code/adverbial.lisp, time-relater-place and cond-relater-place).
;;; where in 2.2: code/adverbial.lisp:119 (time-relater) and code/clause.lisp:175
;;; before: The relaters come after the adverbials, and a relater of time can only be in front-adverbial-1,
;;;    where the second adverbial already is. With one adverbial, (position front) in it is ignored: "However,
;;;    Ruth opened the letter on Monday."
;;; another way: (position end) in all the adverbials.

(def-test fixed-relater-adverbials
  "However, Ruth opened the letter in the kitchen on Monday."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (relaters ((time ((lex "however")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "kitchen")))))))))

(def-test fixed-relater-adverbials-front
  "However, on Monday, Ruth opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (relaters ((time ((lex "however")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday"))) (position front)))))))

(def-test fixed-relater-adverbials-workaround
  "However, Ruth opened the letter in the kitchen on Monday."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (relaters ((time ((lex "however")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday"))) (position end)))
            (location ((cat pp)
                       (prep ((lex "in")))
                       (np ((cat common) (lex "kitchen")))
                       (position end)))))))


;;; ====================================================================================================
;;; disjunct-comma: The second comma is missing: "The nurse who waited, in spite of the noise opened the letter"
;;; in 2.4: It has both commas; the linearizer leaves out the second one before a period (code/adverbial.lisp,
;;;    make-map-circum).
;;; where in 2.2: code/adverbial.lisp:172 (make-map-circum)
;;; before: An adverbial with commas (synt-funct disjunct) gets one before it when it is at the end of the
;;;    clause, and none after it. The clause need not be at the end of the sentence.
;;; another way: (punctuation ((after ","))) in the role.

(def-test fixed-disjunct-comma
  "The nurse who waited, in spite of the noise, opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common)
                    (lex "nurse")
                    (animate yes)
                    (qualifier ((cat clause)
                                (mood relative)
                                (restrictive yes)
                                (tense past)
                                (scope {^ partic agent})
                                (proc ((type material) (effective no) (lex "wait")))
                                (partic ((agent ((cat common) (animate yes)))))
                                (circum ((concession ((cat pp) (np ((cat common) (lex "noise")))))))))))
            (affected ((cat common) (lex "letter")))))))

(def-test fixed-disjunct-comma-conjunction
  "Ruth waited, in spite of the noise, and Peter left."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (distinct ~(((tense past)
                (proc ((type material) (effective no) (lex "wait")))
                (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
                (circum ((concession ((cat pp) (np ((cat common) (lex "noise"))))))))
               ((tense past)
                (proc ((type material) (effective no) (lex "leave")))
                (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter"))))))))))

(def-test fixed-disjunct-comma-workaround
  "The nurse who waited, in spite of the noise, opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common)
                    (lex "nurse")
                    (animate yes)
                    (qualifier ((cat clause)
                                (mood relative)
                                (restrictive yes)
                                (tense past)
                                (scope {^ partic agent})
                                (proc ((type material) (effective no) (lex "wait")))
                                (partic ((agent ((cat common) (animate yes)))))
                                (circum ((concession ((cat pp)
                                                      (np ((cat common) (lex "noise")))
                                                      (punctuation ((after ",")))))))))))
            (affected ((cat common) (lex "letter")))))))


;;; ====================================================================================================
;;; header-capital: No capital after a header when a relater comes first: "Saturday -- then Ruth opened the letter"
;;; in 2.4: See code/adverbial.lisp, next-to-header.
;;; where in 2.2: code/adverbial.lisp:341 (next-to-header)
;;; before: It gives a capital to front-adverbial-1 or to the subject. A relater of condition is in
;;;    front-adverbial-2.
;;; another way: (punctuation ((capitalize yes))) in the relater.

(def-test fixed-header-capital
  "Saturday -- Then Ruth opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (circum ((time ((cat date) (day-name ((lex "Saturday"))) (position header)))))
   (relaters ((cond ((lex "then")))))))

(def-test fixed-header-capital-workaround
  "Saturday -- Then Ruth opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (circum ((time ((cat date) (day-name ((lex "Saturday"))) (position header)))))
   (relaters ((cond ((lex "then") (punctuation ((capitalize yes)))))))))


;;; ====================================================================================================
;;; wh-adverbials: An adverbial comes before the question word: "On Monday, where did Ruth sleep?"
;;; in 2.4: In wh-questions and relative clauses all stay at the end (code/adverbial.lisp, make-map-circum).
;;;    In statements and yes-no questions the second one still goes to the front.
;;; where in 2.2: code/adverbial.lisp:172 (make-map-circum)
;;; before: The second adverbial without a position goes to the front, and the one that is asked about counts
;;;    as the first. In a relative clause it comes between that and the subject: "The letter that on Monday,
;;;    Ruth opened in the kitchen."
;;; another way: (position end) in the adverbial.

(def-test fixed-wh-adverbials
  "Where did Ruth sleep on Monday?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ circum location})
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))))

(def-test fixed-wh-adverbials-relative
  "The letter that Ruth opened in the kitchen on Monday."
  ((cat common)
   (lex "letter")
   (qualifier ((cat clause)
               (mood relative)
               (tense past)
               (scope {^ partic affected})
               (proc ((type material) (lex "open")))
               (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
                        (affected ((animate no)))))
               (circum ((location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "kitchen")))))
                        (time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))))))

(def-test fixed-wh-adverbials-workaround
  "Where did Ruth sleep on Monday?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ circum location})
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat pp) (position end) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))))


;;; ====================================================================================================
;;; ellipsis-level: Ellipsis only works for two clauses that are the whole input
;;; in 2.4: At every level and for any number of clauses, all or none (code/complex.lisp, ellipsis;
;;;    code/types.lisp, every-conjunct). Test t404 has the ellipsis now: "when bears bite people and dogs
;;;    cats".
;;; where in 2.2: code/complex.lisp:214 (def-conj ellipsis)
;;; before: The paths on the left side of the pairs, ({^ constituent1 ...} ...), start one level above the
;;;    conjunction. That is the same place only at the top. For three or more clauses there is no rule.

(def-test fixed-ellipsis-level
  "Ruth slept because Peter opened the letter and closed the door."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (lex "Ruth") (gender feminine) (animate yes) (index ((concept ruth)))))))
   (circum ((reason ((cat clause)
                     (complex conjunction)
                     (distinct ~(((cat clause)
                                  (tense past)
                                  (proc ((type material) (lex "open")))
                                  (partic ((agent ((cat proper)
                                                   (lex "Peter")
                                                   (gender masculine)
                                                   (animate yes)
                                                   (index ((concept peter)))))
                                           (affected ((cat common) (lex "letter") (index ((concept letter))))))))
                                 ((cat clause)
                                  (tense past)
                                  (proc ((type material) (lex "close")))
                                  (partic ((agent ((cat proper)
                                                   (lex "Peter")
                                                   (gender masculine)
                                                   (animate yes)
                                                   (index ((concept peter)))))
                                           (affected ((cat common) (lex "door") (index ((concept door))))))))))))))))

(def-test fixed-ellipsis-level-three
  "Ruth opened the letter, closed the door and slept."
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (semantics ((index ((concept ruth)))))))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (lex "close")))
                (partic ((agent ((cat proper)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (semantics ((index ((concept ruth)))))))
                         (affected ((cat common) (lex "door"))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (semantics ((index ((concept ruth))))))))))))))


;;; ====================================================================================================
;;; partitive-determiner: "Most of the letters" for most of my letters, "All of this letters"
;;; in 2.4: What follows of has the determiner of the whole phrase. A determiner that cannot be said makes the
;;;    phrase fail; only (determiner none) leaves it out (code/np.lisp, determiner-definite, np-determiner).
;;; where in 2.2: code/determiner.lisp:642 (full-quantifier given), :691 and :700 (demonstrative-det);
;;;    code/np.lisp:283 and :289 (opt)
;;; before: A quantifier chooses the article before my or this has its turn, and with (partitive yes) this and
;;;    that are always singular. The parts of the noun phrase that then cannot be said are in an opt, so they
;;;    are left out without a word: "Letters." for enough of the letters.
;;; another way: (cat partitive), with the quantifier in part and my letters in part-of.

(def-test fixed-partitive-determiner
  "Most of my letters."
  ((cat common)
   (lex "letter")
   (partitive yes)
   (number plural)
   (superlative yes)
   (orientation +)
   (possessor ((cat personal-pronoun) (person first)))))

(def-test fixed-partitive-determiner-near
  "All of these letters."
  ((cat common) (lex "letter") (partitive yes) (number plural) (total +) (distance near)))

(def-test fixed-partitive-determiner-near-few
  "Few of these letters."
  ((cat common) (lex "letter") (partitive yes) (number plural) (orientation -) (distance near)))

(def-test fixed-partitive-determiner-enough
  "Enough of the letters."
  ((cat common)
   (lex "letter")
   (partitive yes)
   (number plural)
   (evaluative yes)
   (evaluation +)
   (orientation +)))

(def-test fixed-partitive-determiner-workaround
  "Most of my letters."
  ((cat partitive)
   (part ((cat common) (definite no) (number plural) (superlative yes) (orientation +)))
   (part-of ((cat common)
             (lex "letter")
             (number plural)
             (possessor ((cat personal-pronoun) (person first)))))))


;;; ====================================================================================================
;;; partitive-indefinite: "Large number of some ships" for some of the ships with (definite no)
;;; in 2.4: The three tests are no longer ignored (code/types.lisp, definite-after-of; code/determiner.lisp,
;;;    quantifier1).
;;; where in 2.2: code/determiner.lisp:360 (quantifier1), :450 and :501 (system open), :801 (article-det)
;;; before: (partitive yes) with (definite no) is meant for the open quantifiers: a large number of ships. All
;;;    the others come out as one of these, or lose the quantifier. The open ones have lost their article.
;;; another way: (cat partitive), with enough in part and cars in part-of.

(def-test fixed-partitive-indefinite
  "Some of the ships."
  ((cat common)
   (lex "ship")
   (orientation +)
   (number plural)
   (definite no)
   (reference-number plural)
   (selective yes)
   (partitive yes)))

(def-test fixed-partitive-indefinite-enough
  "Enough of the cars."
  ((cat common)
   (lex "car")
   (definite no)
   (number plural)
   (evaluative yes)
   (evaluation +)
   (partitive yes)
   (orientation +)))

(def-test fixed-partitive-indefinite-number
  "A small number of cars."
  ((cat common) (lex "car") (definite no) (number plural) (partitive yes) (orientation -)))

(def-test fixed-partitive-indefinite-workaround
  "Enough of the cars."
  ((cat partitive)
   (part ((cat common) (definite no) (number plural) (evaluative yes) (evaluation +) (orientation +)))
   (part-of ((cat common) (lex "car") (number plural)))))


;;; ====================================================================================================
;;; quantifier-some: "More letters" for some letters
;;; in 2.4: See code/determiner.lisp, quant-count-plural and quant-mass.
;;; where in 2.2: code/determiner.lisp:409 (quant-cppos-comp)
;;; before: (orientation +) without a degree is some, but no branch says it. Many needs (degree +), a few
;;;    needs (degree -), and the next branch, more, asks for (comparative yes) and also takes an input without
;;;    it. For butter only the open quantifiers are left, and those have no room for Ruth's.
;;; another way: (selective yes) instead of (orientation +).

(def-test fixed-quantifier-some
  "Some letters."
  ((cat common) (lex "letter") (definite no) (orientation +) (number plural)))

(def-test fixed-quantifier-some-few
  "A few of the letters."
  ((cat common) (lex "letter") (partitive yes) (number plural) (orientation +) (degree -)))

(def-test fixed-quantifier-some-mass
  "Some of Ruth's butter."
  ((cat common)
   (lex "butter")
   (partitive yes)
   (countable no)
   (orientation +)
   (possessor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))

(def-test fixed-quantifier-some-workaround
  "Some letters."
  ((cat common) (lex "letter") (definite no) (selective yes) (number plural)))


;;; ====================================================================================================
;;; quantifier-pronoun: "Few of the them", "Each it" for all of it, "Both of it"
;;; in 2.4: See code/determiner.lisp, article-det, and total and mass quantifiers with a pronoun.
;;; where in 2.2: code/determiner.lisp:767 (article-det, pronouns); src/linearize3.lisp:733 (morph-pronoun)
;;; before: The article the after a quantifier is also said before a pronoun. All of it is only possible if
;;;    the pronoun is plural, so another word is taken, and of is lost. For (number dual) FUF has no pronoun.

(def-test fixed-quantifier-pronoun
  "Few of them."
  ((cat personal-pronoun) (partitive yes) (number plural) (orientation -)))

(def-test fixed-quantifier-pronoun-all
  "All of it."
  ((cat personal-pronoun) (partitive yes) (number singular) (total +)))

(def-test fixed-quantifier-pronoun-both
  "Both of them."
  ((cat personal-pronoun) (partitive yes) (number dual) (total +)))

(def-test fixed-quantifier-pronoun-little
  "Little of it."
  ((cat personal-pronoun) (partitive yes) (number singular) (countable no) (orientation -)))


;;; ====================================================================================================
;;; quantifier-number: "Letter" for few letters
;;; in 2.4: With a quantifier the default is plural (code/types.lisp, counts-several).
;;; where in 2.2: code/np.lisp:579 (cardinal-number)
;;; before: A noun phrase without a number and without a cardinal is singular. No quantifier can count one
;;;    letter, so it is left out.
;;; another way: (number plural).

(def-test fixed-quantifier-number
  "Few letters."
  ((cat common) (lex "letter") (definite no) (orientation -)))

(def-test fixed-quantifier-number-workaround
  "Few letters."
  ((cat common) (lex "letter") (definite no) (orientation -) (number plural)))


;;; ====================================================================================================
;;; status-number: "Other two letters" for two other letters
;;; in 2.4: The number is first if the phrase is indefinite (code/types.lisp, number-first).
;;; where in 2.2: code/determiner.lisp:91 and :177 (pattern)
;;; before: The order is always determiner, status, number, which is right only after a definite article: the
;;;    other two letters.
;;; another way: other as a describer.

(def-test fixed-status-number
  "Two other letters."
  ((cat common) (lex "letter") (status "other") (definite no) (cardinal ((value 2)))))

(def-test fixed-status-number-workaround
  "Two other letters."
  ((cat common) (lex "letter") (describer ((lex "other"))) (definite no) (cardinal ((value 2)))))


;;; ====================================================================================================
;;; ordinal-cardinal: "The two ships" for the second two ships
;;; in 2.4: See code/determiner.lisp, ordinal.
;;; where in 2.2: code/determiner.lisp:334 (ordinal); code/np.lisp:554 (opt)
;;; before: With a cardinal only first, next, last and other are allowed. Any other ordinal is left out
;;;    without a word.
;;; another way: The two numbers as describers.

(def-test fixed-ordinal-cardinal
  "The second two ships."
  ((cat common) (lex "ship") (ordinal ((value 2))) (cardinal ((value 2)))))

(def-test fixed-ordinal-cardinal-workaround
  "The second two ships."
  ((cat common)
   (lex "ship")
   (number plural)
   (describer ((cat list) (elements ~(((cat ordinal) (value 2)) ((cat cardinal) (value 2))))))))


;;; ====================================================================================================
;;; each-every: "Ship" with (reference-type distributive), "Each ship" for practically every ship
;;; in 2.4: Each by default; every with (reference-type collective) or an adverb. The two tests are no longer
;;;    ignored.
;;; where in 2.2: code/determiner.lisp:867 to :875 (each-every)
;;; before: Each or every is chosen without a rule: distributive and collective are not values of
;;;    reference-type, so the determiner fails and is left out, and an adverb in the determiner is not used.

(def-test fixed-each-every
  "Each ship."
  ((cat np) (total +) (number singular) (reference-type distributive) (lex "ship")))

(def-test fixed-each-every-adverb
  "Practically every ship."
  ((cat np) (determiner ((total +) (adverb ((lex "practically"))))) (number singular) (lex "ship")))


;;; ====================================================================================================
;;; means-determiner: "Ruth came by train" for by this train
;;; in 2.4: The determiner is left out only if the input asks for nothing that needs one (code/types.lisp,
;;;    needs-determiner).
;;; where in 2.2: code/adverbial.lisp:780 and :799, (np ((determiner none)))
;;; before: By train and by car have no determiner, and the grammar takes away the one that the input asks
;;;    for.
;;; another way: by this train as an instrument.

(def-test fixed-means-determiner
  "Ruth came by this train."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "come")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (pred-modif ((means ((cat pp) (np ((cat common) (lex "train") (distance near)))))))))

(def-test fixed-means-determiner-number
  "Ruth came by the two trains."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "come")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (pred-modif ((means ((cat pp) (np ((cat common) (lex "train") (cardinal ((value 2)))))))))))

(def-test fixed-means-determiner-workaround
  "Ruth came by this train."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "come")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (pred-modif ((instrument ((cat pp)
                             (prep ((lex "by")))
                             (np ((cat common) (lex "train") (distance near)))))))))


;;; ====================================================================================================
;;; partitive-recipient: "Peter offered the letter to 2 to my nurses"
;;; in 2.4: The recipient has question-prep instead of prep (code/transitivity.lisp).
;;; where in 2.2: code/transitivity.lisp:487 (prep of the possessor)
;;; before: The recipient has a feature prep, to, for questions and for the prepositional phrase. In a
;;;    partitive, prep is the constituent of, so that becomes to.

(def-test fixed-partitive-recipient
  "Peter offered the letter to two of my nurses."
  ((cat clause)
   (tense past)
   (proc ((type composite) (relation-type possessive) (lex "offer")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected {^ possessor})
            (possessor ((cat partitive)
                        (part ((cat common) (definite no) (cardinal ((value 2)))))
                        (part-of ((cat common)
                                  (lex "nurse")
                                  (number plural)
                                  (possessor ((cat personal-pronoun) (person first)))))))
            (possessed ((cat common) (lex "letter")))))
   (dative-move no)))

(def-test fixed-partitive-recipient-first
  "Peter offered two of my nurses the letter."
  ((cat clause)
   (tense past)
   (proc ((type composite) (relation-type possessive) (lex "offer")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected {^ possessor})
            (possessor ((cat partitive)
                        (part ((cat common) (definite no) (cardinal ((value 2)))))
                        (part-of ((cat common)
                                  (lex "nurse")
                                  (number plural)
                                  (possessor ((cat personal-pronoun) (person first)))))))
            (possessed ((cat common) (lex "letter")))))))


;;; ====================================================================================================
;;; recipient-number: "Peter offered the letter to the 2 nurses"
;;; in 2.4: The dative is a pp from the start (code/voice.lisp), and the determiner chooses between two and 2
;;;    itself (code/determiner.lisp, cardinal-value).
;;; where in 2.2: code/voice.lisp:310 and :322 (dative)
;;; before: The dative gets its cat, pp, very late. In its last pass FUF visits each constituent only once,
;;;    and the number in the determiner is not among them, so it stays in digits.
;;; another way: (digit no) in the cardinal or the ordinal.

(def-test fixed-recipient-number
  "Peter offered the letter to the two nurses."
  ((cat clause)
   (tense past)
   (proc ((type composite) (relation-type possessive) (lex "offer")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected {^ possessor})
            (possessor ((cat common) (lex "nurse") (cardinal ((value 2)))))
            (possessed ((cat common) (lex "letter")))))
   (dative-move no)))

(def-test fixed-recipient-number-ordinal
  "Peter offered the letter to the second nurse."
  ((cat clause)
   (tense past)
   (proc ((type composite) (relation-type possessive) (lex "offer")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected {^ possessor})
            (possessor ((cat common) (lex "nurse") (ordinal ((value 2)))))
            (possessed ((cat common) (lex "letter")))))
   (dative-move no)))

(def-test fixed-recipient-number-workaround
  "Peter offered the letter to the two nurses."
  ((cat clause)
   (tense past)
   (proc ((type composite) (relation-type possessive) (lex "offer")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected {^ possessor})
            (possessor ((cat common) (lex "nurse") (cardinal ((value 2) (digit no)))))
            (possessed ((cat common) (lex "letter")))))
   (dative-move no)))


;;; ====================================================================================================
;;; recipient-long-distance: "To whom does Dan think Peter offered the letter?" does not end
;;; in 2.4: Clause-level has only the two features that are needed, as for the other roles.
;;; where in 2.2: code/voice.lisp:311, (clause-level {^4})
;;; before: With (dative-move no) the recipient has the whole clause that it is in as its clause-level, so the
;;;    FD has a circle. If the scope is in another clause, the search for what is under scope goes round in
;;;    it. The relative clause, the nurse to whom Dan thinks Peter offered the letter, is the same.
;;; another way: Without (dative-move no); the sentence is the same.

(def-test fixed-recipient-long-distance
  "To whom does Dan think Peter offered the letter?"
  ((cat clause)
   (mood wh)
   (scope {^ partic phenomenon partic possessor})
   (proc ((type mental) (lex "think") (object-clause that) (transitive yes)))
   (partic ((processor ((cat proper) (animate yes) (lex "Dan")))
            (phenomenon ((cat clause)
                         (tense past)
                         (dative-move no)
                         (binder ((lex "")))
                         (mood bound-nominal)
                         (proc ((type composite) (relation-type possessive) (lex "offer")))
                         (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
                                  (affected {^ possessor})
                                  (possessor ((cat common) (lex "nurse") (animate yes)))
                                  (possessed ((cat common) (lex "letter")))))))))))

(def-test fixed-recipient-long-distance-workaround
  "To whom does Dan think Peter offered the letter?"
  ((cat clause)
   (mood wh)
   (scope {^ partic phenomenon partic possessor})
   (proc ((type mental) (lex "think") (object-clause that) (transitive yes)))
   (partic ((processor ((cat proper) (animate yes) (lex "Dan")))
            (phenomenon ((cat clause)
                         (tense past)
                         (binder ((lex "")))
                         (mood bound-nominal)
                         (proc ((type composite) (relation-type possessive) (lex "offer")))
                         (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
                                  (affected {^ possessor})
                                  (possessor ((cat common) (lex "nurse") (animate yes)))
                                  (possessed ((cat common) (lex "letter")))))))))))


;;; ====================================================================================================
;;; partitive-scope: "Whom opened the letter?", "The letters the that Ruth opened"
;;; in 2.4: The pronoun has the features of the phrase one by one, without partitive (code/mood.lisp,
;;;    syntax-of-scoper).
;;; where in 2.2: code/mood.lisp:333, :390 and :445, (syntax {^2 scoper syntax})
;;; before: The pronoun gets all of the syntax of the phrase that it stands for. With (partitive yes) it is
;;;    then a partitive too, some of the nurses, and has an article and the objective case.
;;; another way: The scope without (partitive yes) and without the quantifier.

(def-test fixed-partitive-scope
  "Who opened the letter?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic agent})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common)
                    (lex "nurse")
                    (animate yes)
                    (partitive yes)
                    (number plural)
                    (orientation +)))
            (affected ((cat common) (lex "letter")))))))

(def-test fixed-partitive-scope-relative
  "The letters that Ruth opened."
  ((cat common)
   (lex "letter")
   (number plural)
   (qualifier ((cat clause)
               (mood relative)
               (tense past)
               (scope {^ partic affected})
               (proc ((type material) (lex "open")))
               (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
                        (affected ((cat common)
                                   (lex "letter")
                                   (partitive yes)
                                   (number plural)
                                   (orientation +)))))))))

(def-test fixed-partitive-scope-whose
  "The man some of whose letters Ruth opened."
  ((cat common)
   (lex "man")
   (animate yes)
   (gender masculine)
   (qualifier ((cat clause)
               (mood possessive-relative)
               (tense past)
               (scope {^ partic affected})
               (proc ((type material) (lex "open")))
               (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
                        (affected ((cat common)
                                   (lex "letter")
                                   (partitive yes)
                                   (number plural)
                                   (orientation +)))))))))

(def-test fixed-partitive-scope-workaround
  "Who opened the letter?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic agent})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common) (lex "nurse") (animate yes))) (affected ((cat common) (lex "letter")))))))


;;; ====================================================================================================
;;; determiner-dropped: "My letter" for no letter of mine (nothing to run)
;;; in 2.4: The phrase does not unify. For "a letter of mine" see possessive-alone.
;;; where in 2.2: code/np.lisp:283 and :289 (opt)
;;; before: If two features of the determiner exclude each other, one of them, or the whole determiner, is
;;;    left out without a word. Which one depends on the order of the branches.
;;; - Examples, with (possessor ((cat personal-pronoun) (person first))): (definite no) gives "Letter.", and
;;;    (total -), (total +) and (distance near) give "My letter." (definite no) with (distance near) gives "A
;;;    letter." Without a possessor: (total +) and enough give "All enough letters.", and (total -) and few
;;;    "Few of the letters."


;;; ====================================================================================================
;;; partitive-a-lot: "A lot of of these letters" (nothing to run)
;;; in 2.4: In part only many and several are used (code/np.lisp, partitive).
;;; where in 2.2: code/determiner.lisp:387 (quant-head); code/np.lisp:70 (part)
;;; before: A quantifier in part of a (cat partitive) can be a lot of, lots of or plenty of, which have an of
;;;    of their own. The partitive adds another.
;;; - Example: (cat partitive) with (part ((cat common) (definite no) (number plural) (orientation +) (degree
;;;    +))). The word is chosen at random, so it is not always wrong.


;;; ====================================================================================================
;;; none-of: "No of my letters", "No them", "All the of the letters"
;;; in 2.4: None of and neither of stand where all of does, and no is none without a noun
;;;    (code/determiner.lisp, pre-det-total and quantifier-det).
;;; where in 2.2: code/determiner.lisp:156 and :881 (total -); :189 (pre-det); code/np.lisp:70 (part)
;;; before: (total -) always gives the determiner no, also before of, before a pronoun and without a noun. In
;;;    the part of a (cat partitive), all keeps the article of a noun that is not said.
;;; another way: None as the noun of part, with (determiner none).

(def-test fixed-none-of
  "None of my letters."
  ((cat partitive)
   (part ((cat common) (total -)))
   (part-of ((cat common)
             (lex "letter")
             (number plural)
             (possessor ((cat personal-pronoun) (person first)))))))

(def-test fixed-none-of-pronoun
  "None of them."
  ((cat personal-pronoun) (number plural) (partitive yes) (total -)))

(def-test fixed-none-of-alone
  "Ruth opened none."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (total -) (head ((gap yes)))))))))

(def-test fixed-none-of-all
  "All of the letters."
  ((cat partitive)
   (part ((cat common) (total +) (number plural)))
   (part-of ((cat common) (lex "letter") (number plural)))))

(def-test fixed-none-of-workaround
  "None of my letters."
  ((cat partitive)
   (part ((cat common) (lex "none") (determiner none)))
   (part-of ((cat common)
             (lex "letter")
             (number plural)
             (possessor ((cat personal-pronoun) (person first)))))))


;;; ====================================================================================================
;;; no-more: "More of the letters" for no more letters
;;; in 2.4: (total -) with few, some or most contradicts itself and does not unify (code/determiner.lisp,
;;;    pre-det-total and det-type).
;;; where in 2.2: code/determiner.lisp:642 (full-quantifier given)
;;; before: The determiner that belongs to a quantifier does not look at total, so the negation is lost.
;;; another way: More as a describer.

(def-test fixed-no-more
  "No more letters."
  ((cat common) (lex "letter") (number plural) (total -) (comparative yes) (orientation +)))

(def-test fixed-no-more-less
  "No less butter."
  ((cat common) (lex "butter") (countable no) (total -) (comparative yes) (orientation -)))

(def-test fixed-no-more-workaround
  "No more letters."
  ((cat common) (lex "letter") (number plural) (total -) (describer ((lex "more")))))


;;; ====================================================================================================
;;; possessive-alone: "A letter of my", "Her is open"
;;; in 2.4: Mine, yours, hers, if the possessor is all that is said (code/determiner.lisp,
;;;    possessive-without-noun; code/types.lisp, stands-alone).
;;; where in 2.2: code/determiner.lisp:707 (possessive-det)
;;; before: Without a noun a possessor is Ruth's ("An opera of Verdi's", np-of-4 in inputs/np-tests.lisp), but
;;;    a pronoun stays my.
;;; another way: Mine as a name. (syntax ((case possessive))) in the pronoun gives mine too, but then "Mine am
;;;    open."

(def-test fixed-possessive-alone
  "A letter of mine."
  ((cat common)
   (lex "letter")
   (definite no)
   (qualifier ((np ((cat common) (head ((gap yes))) (possessor ((cat personal-pronoun) (person first)))))))))

(def-test fixed-possessive-alone-subject
  "Hers is open."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common)
                      (head ((gap yes)))
                      (possessor ((cat personal-pronoun) (gender feminine) (animate yes)))))
            (attribute ((cat ap) (lex "open")))))))

(def-test fixed-possessive-alone-name-workaround
  "A letter of Ruth's."
  ((cat common)
   (lex "letter")
   (definite no)
   (qualifier ((np ((cat common)
                    (head ((gap yes)))
                    (possessor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))))

(def-test fixed-possessive-alone-workaround
  "A letter of mine."
  ((cat common) (lex "letter") (definite no) (qualifier ((np ((cat trivial-proper) (lex "mine")))))))


;;; ====================================================================================================
;;; partitive-selective: "Some them" for some of them
;;; in 2.4: See code/np.lisp, determiner-selective; code/determiner.lisp, pre-det.
;;; where in 2.2: code/determiner.lisp:897 (quantifier-det)
;;; before: Some, any and either from (selective yes) are determiners without of, so (partitive yes) is lost,
;;;    and with it my or these.
;;; another way: (cat partitive), with (selective yes) in part.

(def-test fixed-partitive-selective
  "Some of the letters."
  ((cat common) (lex "letter") (number plural) (partitive yes) (selective yes)))

(def-test fixed-partitive-selective-pronoun
  "Any of them."
  ((cat personal-pronoun) (number plural) (partitive yes) (selective yes) (reference-polarity -)))

(def-test fixed-partitive-selective-either
  "Either of my letters."
  ((cat common)
   (lex "letter")
   (partitive yes)
   (selective yes)
   (reference-number dual)
   (possessor ((cat personal-pronoun) (person first)))))

(def-test fixed-partitive-selective-workaround
  "Some of the letters."
  ((cat partitive)
   (part ((cat common) (definite no) (number plural) (selective yes)))
   (part-of ((cat common) (lex "letter") (number plural)))))


;;; ====================================================================================================
;;; partitive-singular: "Letter" for most of the letter
;;; in 2.4: (number singular) with (partitive yes) measures one thing (code/np.lisp, determiner-countable).
;;; where in 2.2: code/determiner.lisp:147 (pre-det total) and :346 (quantifier1)
;;; before: All and the quantifiers need a plural or (countable no). For a part of one letter none fits, and
;;;    it is left out.
;;; another way: (countable no) and (definite yes) instead of (number singular).

(def-test fixed-partitive-singular
  "Most of the letter."
  ((cat common) (lex "letter") (partitive yes) (number singular) (superlative yes) (orientation +)))

(def-test fixed-partitive-singular-all
  "All of my letter."
  ((cat common)
   (lex "letter")
   (partitive yes)
   (number singular)
   (total +)
   (possessor ((cat personal-pronoun) (person first)))))

(def-test fixed-partitive-singular-workaround
  "Most of the letter."
  ((cat common)
   (lex "letter")
   (partitive yes)
   (countable no)
   (definite yes)
   (superlative yes)
   (orientation +)))


;;; ====================================================================================================
;;; quantifier-name: "Paris" for most of Paris
;;; in 2.4: See code/np.lisp, basic-proper-determiner; code/types.lisp, needs-words and one-name.
;;; where in 2.2: code/np.lisp:490 (basic-proper-determiner)
;;; before: A name takes the branch without a determiner, which looks at neither quantifiers nor (total -).
;;; another way: The name as a common noun, with "most of" as describer.

(def-test fixed-quantifier-name
  "Most of Paris."
  ((cat proper) (lex "Paris") (partitive yes) (superlative yes) (orientation +)))

(def-test fixed-quantifier-name-none
  "None of the Smiths."
  ((cat proper) (lex "Smith") (number plural) (partitive yes) (total -)))

(def-test fixed-quantifier-name-workaround
  "Most of Paris."
  ((cat common) (lex "Paris") (countable no) (definite no) (describer ((lex "most of")))))


;;; ====================================================================================================
;;; modal-question: A question puts all the words of a modal before the subject: "Has to Ruth open the letter?"
;;; in 2.4: The auxiliary is in front, with "do" for "has to", "used to" and "needs to", and the rest is after
;;;    the subject (code/verb-group.lisp, modal-around-subject; code/types.lisp, divided-modal). Also with
;;;    inversion: "Never does Ruth have to open the letter".
;;; where in 2.2: code/mood.lisp:57 (fronted-aux)
;;; before: A modal that is given as a string of several words (has to, is going to, ought to, had better) is
;;;    one word for the verb group, so the question moves all of it.

(def-test fixed-modal-question
  "Does Ruth have to open the letter?"
  ((cat clause)
   (mood yes-no)
   (tense present)
   (deontic-modality "has to")
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test fixed-modal-question-going-to
  "Is Ruth going to open the letter?"
  ((cat clause)
   (mood yes-no)
   (tense present)
   (epistemic-modality "is going to")
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))


;;; ====================================================================================================
;;; particle-preposition: A particle goes behind a prepositional phrase: "Ruth put with the letter up."
;;; in 2.4: Before a pp the particle is in front by default (code/clause.lisp, particle-position).
;;; where in 2.2: code/clause.lisp:235 (particle)
;;; before: The particle is placed after the object, and a second participant that is a pp is the object too.

(def-test fixed-particle-preposition
  "Ruth put up with the letter."
  ((cat clause)
   (tense past)
   (proc ((type lexical)
          (lex "put")
          (particle "up")
          (subcat ((1 {^3 lex-roles bearer}) (2 {^3 lex-roles target})))))
   (lex-roles ((bearer ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "with"))) (np ((cat common) (lex "letter")))))))))


;;; ====================================================================================================
;;; passive-one-participant: A verb with only one participant has a passive: "Ruth was slept." (nothing to run)
;;; in 2.4: The input does not unify (code/passive.lisp, passive-without-subject; tests passive-refused in
;;;    inputs/surge24.lisp). An event without an agent, (agentive no), is as before: "The letter was opened."
;;; where in 2.2: code/voice.lisp:221 (voice-normal, the branch for (fset (1)))
;;; before: With one participant the voice is not looked at: (voice passive) changes only the verb, and the
;;;    agent becomes the subject of the passive.


;;; ====================================================================================================
;;; position-ignored: The position of a relater or an adverbial in the middle is ignored: "However, Ruth slept."
;;; in 2.4: (position end) and (position middle) are places, others do not unify (code/parenthetical.lisp).
;;; where in 2.2: code/adverbial.lisp:119 (time-relater), :172 (make-map-circum)
;;; before: time-relater does not look at position. In a role of circum an unknown position goes on to the
;;;    branch for no position.

(def-test fixed-position-ignored
  "Ruth slept, however."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (relaters ((time ((cat adv) (lex "however") (position end)))))))


;;; ====================================================================================================
;;; relater-comma: A comma is missing before a relater in front: "Peter knows that however, Ruth slept."
;;; in 2.4: A comma on both sides, except for "then" (code/adverbial.lisp, commas-in-front).
;;; where in 2.2: code/adverbial.lisp:126 (time-relater)
;;; before: The relater has only the comma after it.

(def-test fixed-relater-comma
  "Peter knows that, however, Ruth slept."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood bound-nominal)
                         (tense past)
                         (proc ((type material) (effective no) (lex "sleep")))
                         (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
                         (relaters ((time ((cat adv) (lex "however")))))))))))


;;; ====================================================================================================
;;; conjunction-frame: Interjection, response, addressee and adverbs of a conjunction of clauses are lost: "Ruth slept and Peter left."
;;; in 2.4: The first three are said; pre-adverb, adverb and the others in the middle do not unify
;;;    (code/complex.lisp).
;;; where in 2.2: code/complex.lisp:135 (complex-clause-adverbial)
;;; before: Only the adverbials in front and at the end are taken from the conjunction. (The interjection,
;;;    response and addressee are new in 2.4.)

(def-test fixed-conjunction-frame
  "Alas, Ruth slept and Peter left."
  ((cat clause)
   (complex conjunction)
   (interjection ((lex "alas")))
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth"))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "leave")))
                (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter"))))))))))


;;; ====================================================================================================
;;; relative-of-pronoun: "I, who am tired, slept." runs out of backtracking
;;; in 2.4: It has the person of the pronoun (code/np.lisp, noun-person); also "Sam and I, who are tired".
;;; where in 2.2: code/np.lisp:367 (common), :430 (proper)
;;; before: In the relative clause the place of the pronoun is a noun phrase with a noun, and this is always
;;;    third person. The index says that it is the first or the second.

(def-test fixed-relative-of-pronoun
  "I, who am tired, slept."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat personal-pronoun)
                    (person first)
                    (number singular)
                    (qualifier ((cat clause)
                                (mood relative)
                                (restrictive no)
                                (scope {^ partic carrier})
                                (proc ((type ascriptive)))
                                (partic ((carrier ((cat common) (animate yes)))
                                         (attribute ((cat ap) (lex "tired")))))))))))))


;;; ====================================================================================================
;;; describer-in-head: The describer of one of several nouns in the head is lost: "The king and queen slept."
;;; in 2.4: describer and classifier are said, what else belongs to the whole phrase does not unify
;;;    (code/np.lisp, described-noun).
;;; where in 2.2: code/gr-modular.lisp:175 (np-head)
;;; before: A noun in the head is only a word; nothing looks at its describer or classifier.

(def-test fixed-describer-in-head
  "The king and old queen slept."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat common)
                    (number plural)
                    (head ((complex conjunction)
                           (distinct ~(((lex "king"))
                                       ((lex "queen") (describer ((lex "old"))))))))))))))


;;; ====================================================================================================
;;; attribute-lost: An attribute that cannot be said takes the whole clause with it: "It is." for "Ruth is happy" (nothing to run)
;;; in 2.4: The input does not unify (code/transitivity.lisp, ascriptive-mode; tests attr-refused in
;;;    inputs/surge24.lisp).
;;; where in 2.2: code/transitivity.lisp:226 (ascriptive-mode, equative)
;;; before: If the attributive mode fails, the equative one is tried. It wants identified and identifier, and
;;;    does not mind that the input has carrier and attribute: both of its participants are empty, and become
;;;    pronouns. The same happens to a participant of another process, such as agent.
;;; - Example: (attribute ((cat ap) (lex "happy") (polarity -))), where polarity can only be positive,
;;;    negative or equal.


;;; ====================================================================================================
;;; participant-lost: "There" and "it rains" lose a participant that they do not have: "There was the letter." (nothing to run)
;;; in 2.4: That branch and the equative one are not for them (has-location in code/types.lisp): the clause
;;;    fails.
;;; where in 2.2: code/transitivity.lisp (locative-mode)
;;; before: When the participants did not fit in "there" or "it", the clause was tried as any other locative:
;;;    existential and natural-phenom are kinds of locative. That branch took the participants, and the voice
;;;    said only "there" or "it".
;;; - Example: (proc ((type existential))) with located and attribute: the attribute is left out. (proc ((type
;;;    natural-phenom) (lex "rain"))) with carrier: "It rained."


;;; ====================================================================================================
;;; attribute-missing: Without an attribute "be" says "nil": "Ruth is nil." (nothing to run)
;;; in 2.4: role-missing and word-missing in code/types.lisp: the clause or the phrase fails. Not for what is
;;;    under scope (How is Ruth?) or left out by (verb-phrase-ellipsis yes). For (cat phrase), (cat list) and
;;;    others see category-missing.
;;; where in 2.2: code/transitivity.lisp (ascriptive-mode)
;;; before: The complement had no category, so it became an adjective phrase, and its word was nil. The same
;;;    for "become", "make", "push", a location and a time. Any adjective, adverb or noun without lex said
;;;    nil: "the nil letter".
;;; - Example: (proc ((type ascriptive))) (partic ((carrier ((cat proper) (lex "Ruth"))))).


;;; ====================================================================================================
;;; comparative-number: A number and (comparative yes) in a noun phrase lose the comparative: "Ruth opens two letters."
;;; in 2.4: "Two more letters", and with (orientation -) "two fewer letters" (more-with-number in
;;;    code/determiner.lisp). It is indefinite: with (definite yes) or a possessor it does not unify. Neither
;;;    does a number with superlative, evaluative or orientation alone. (degree ...) with a number is still
;;;    ignored, because c49 and c49a in inputs/circum.lisp have it: "100 hikers".
;;; where in 2.2: code/determiner.lisp
;;; before: A number excludes a quantifier, and the features of the quantifier were then not looked at.
;;; - Example: ((cat common) (lex "letter") (number plural) (orientation +) (comparative yes) (definite no)
;;;    (cardinal ((value 2)))) should be "two more letters", or not unify.

(def-test fixed-comparative-number
  "Ruth opened two more letters."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter") (number plural) (definite no) (comparative yes)
                       (cardinal ((value 2)))))))))

(def-test fixed-comparative-number-fewer
  "Ruth opened two fewer letters."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter") (number plural) (definite no) (comparative yes) (orientation -)
                       (cardinal ((value 2)))))))))


;;; ====================================================================================================
;;; adverb-in-adjective: (adverb ...) in an adjective phrase is lost: "Ruth is tired."
;;; in 2.4: It is said before everything else, also with a modifier: "also very tired" (degree-phrase in
;;;    code/gr-modular.lisp). In a pp it is the adverb of the prep. (cat adj) with a feature of a phrase does
;;;    not unify (has-of-phrase in code/types.lisp), and neither does "how very tired" (how-refused).
;;; where in 2.2: code/gr-modular.lisp (degree-phrase)
;;; before: An adjective phrase has no adverb: its word is modifier. A feature that it does not have is
;;;    ignored. The same in an adverb phrase and in a pp, and with a modifier in (cat adj): "a tired nurse".
;;; - Example: ((cat ap) (lex "tired") (adverb ((cat adv) (lex "very")))).

(def-test fixed-adverb-in-adjective
  "Ruth is very tired."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat ap) (lex "tired") (adverb ((cat adv) (lex "very")))))))))


;;; ====================================================================================================
;;; category-missing: Some constituents without a category become a clause, "it is": "Ruth opens it's the letter."
;;; in 2.4: focusing-adverb is an adverb by default (adverb-by-default in code/types.lisp). Otherwise what has
;;;    nothing of a clause fails (category-refused), and so does what has a process in the place of a noun
;;;    phrase (clause-refused), a list with no elements, and a phrase, a tag, an interjection or a number with
;;;    nothing to say.
;;; where in 2.2: code/gr-modular.lisp, code/focusing.lisp
;;; before: The first category that the grammar tries is the clause, and a clause with nothing in it is "it
;;;    is".
;;; - Example: (focusing-adverb ((lex "only"))) in a noun phrase: "it's the letter". With (cat adv) it is
;;;    "only the letter".
;;; - Example: "give" with possessed and neither possessor nor affected: "Ruth gave it's the letter."
;;; - Example: "know" with the phenomenon ((proc ...) (partic ...)), a clause without a category: "Ruth knows
;;;    it."
;;; - A complement with (cat phrase) and no lex says nil, and one with (cat list) and no elements "<unknown
;;;    cat LIST: nil>".

(def-test fixed-category-missing
  "Ruth opened only the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter") (focusing-adverb ((lex "only")))))))))


;;; ====================================================================================================
;;; infinitive-past: (tense past) in an infinitive or participle is lost: "Ruth wants to sleep."
;;; in 2.4: "To have slept", "having slept" (past-with-have in code/types.lisp), but not in a clause that is
;;;    past: "Ruth wanted to sleep." The tests t218, ja, jb and jc in inputs have (tense past) in both:
;;;    "demanded ALL-DLC to be activated". What was earlier there has (tense past-perfect). A future tense
;;;    does not unify (tense-possible), and neither does past in an imperative.
;;; where in 2.2: code/verb-group.lisp (tense-selection)
;;; before: The ending of the verb group is given by the mood, and past has no other sign than that ending.
;;; - Example: "want" with the phenomenon ((cat clause) (mood to-infinitive) (tense past) ...) should be "to
;;;    have slept", or not unify.
;;; - A future tense gave "Ruth wants will sleep."

(def-test fixed-infinitive-past
  "Ruth wants to have slept."
  ((cat clause)
   (proc ((type mental) (lex "want")))
   (partic ((processor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (phenomenon ((cat clause) (mood to-infinitive) (tense past) (controlled {^ partic agent})
                         (proc ((type material) (effective no) (lex "sleep")))
                         (partic ((agent ((index {^4 processor index})))))))))))


;;; ====================================================================================================
;;; spelling: Plurals, participles and comparatives that the rules form wrongly
;;; in 2.4: Consonants are doubled by the number of syllables, with a list of exceptions (doubles-final);
;;;    about 180 more irregular verbs and 90 plurals. More and most are chosen by the form of the adjective,
;;;    and (inflected yes) or (inflected no) overrides it.
;;; where in 2.2: src/linearize3.lisp:669 (FORM-PAST), :691 (FORM-ING), :847 (FORM-ADJ), :908 (PLURALIZE)
;;; before: Consonants are doubled without looking at the stress (visitted), z is not doubled (quizes), and
;;;    -ch always takes -es (stomaches). Many irregular verbs are missing (thinked, speaked, hearred). Every
;;;    adjective takes -er and -est unless the input says (inflected no): "beautifuler".
;;; another way: store-verbs and store-plurals.

(def-test fixed-spelling-quizzes
  "The quizzes."
  ((cat common) (number plural) (lex "quiz")))

(def-test fixed-spelling-stomachs
  "The stomachs."
  ((cat common) (number plural) (lex "stomach")))

(def-test fixed-spelling-worse
  "Ruth is worse."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat ap) (lex "bad") (comparative yes)))))))

(def-test fixed-spelling-more
  "The garden is more beautiful."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common) (lex "garden")))
            (attribute ((cat ap) (lex "beautiful") (comparative yes)))))))

(def-test fixed-spelling-more-workaround
  "The garden is more beautiful."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common) (lex "garden")))
            (attribute ((cat ap) (lex "beautiful") (comparative yes) (inflected no)))))))


;;; ====================================================================================================
;;; tense-from-pattern: A temporal pattern (tpattern) gives the wrong tense: "Ruth reads the letter." for the past (nothing to run)
;;; in 2.4: The relations are Allen's, with all that follows from them (code/tpat.lisp), and the clause passes
;;;    tpattern and aspect on (code/types.lisp, tense-by-tpattern). A contradiction does not unify. Tests:
;;;    inputs/tpattern.lisp.
;;; where in 2.2: code/tpat.lisp:158 (tpattern-unify-relation), :65; code/verb-group.lisp:143
;;;    (tense-selection)
;;; before: Four errors. Only the relations of the same two times are compared, and "the event is before the
;;;    speech time" is not seen to contradict "the speech time is before the event", nor anything that follows
;;;    from two relations. The patterns of tenses 8, 18, 33 and 36 are wrong, 22 to 24 have none, and some are
;;;    true for two tenses. In the clause, tpattern and aspect are ignored without a word. The fifth reference
;;;    time is misspelled, :r4.
;;; - Example: (proc ((type material) (tpattern ((:et :before :st))) (lex "read"))) gives "Ruth reads the
;;;    letter." This is the example of the manual (doc/surge.tex). The pattern of "Ruth will read the letter",
;;;    ((:st :precedes :rt0)), gives "Ruth read the letter." 28 of the 36 tenses are wrong when their patterns
;;;    in inputs/tpattern.lisp are in the process, and nearly all in the clause.


;;; ====================================================================================================
;;; fuf-undo: FUF: a feature can keep the value of a branch that failed (nothing to run)
;;; in 2.4: The list of changes has the pair itself (src/backtrack.lisp).
;;; where in 2.2: src/backtrack.lisp:252 (undo-one)
;;; before: To undo the change of a value FUF looks for the pair at its path again. If the value there is a
;;;    pointer to another pointer, it finds another pair than the one that was changed, and this one keeps its
;;;    new value.
;;; - Example: the input ((d 4) (a {b}) (b {c})) with the grammar ((alt (((a 1) (d 2)) ((a 3))))). 2.2 gives b
;;;    3 and c 1, the value of the first branch. Right is b {c} and c 3.


;;; ====================================================================================================
;;; fuf-undo-special: FUF: backtracking stops with an error after a special attribute of the input met a path (nothing to run)
;;; in 2.4: The path is that of the attribute in the input (src/type.lisp). Test:
;;;    tpattern-refused-two-aspects-and-a-pattern-in-the-process in inputs/tpattern.lisp.
;;; where in 2.2: src/type.lisp:299 (special-unify)
;;; before: A special attribute, as tpattern or cset, has a value in the input, and a path to another one in
;;;    the grammar. The change is noted with a path that is nil in this case. When the branch fails later, the
;;;    undo of the change stops with "The value NIL is not of type PATH".
;;; - It was found with (aspect process) in a clause and (aspect stative) with a tpattern in its process, once
;;;    the clause of 2.4 passed its tpattern to the verb. The grammar of 2.2 has no such path for tpattern.


;;; ====================================================================================================
;;; files: Slips in the files (nothing to run)
;;; - inputs/circum.lisp:125: store-verbs gives "ran" as the past participle of run (should be "run").
;;; - inputs/circum.lisp:904: store-verbs gives "came from" as the past participle of come from (should be
;;;    "come from").
;;; - code/determiner.lisp:439: a stray "-" at the start of the line, before ((evaluative #(under yes)). It is
;;;    neither in the original 2.2 nor in 2.3.
;;; - inputs/circum.lisp, c20, c30, c47: an index path leads nowhere (one level too many or too few), so the
;;;    pronoun is not bound.
;;; - inputs/circum.lisp, c40: relation-mode is not an attribute (relation-type?).
;;; - inputs/circum.lisp, c42 and c52: "then" is not an attribute of a clause and is ignored.
;;; - inputs/circum.lisp, c45: (effective no) stands outside proc and is ignored.
;;; - c102 and c103 expect the misspelling "controled".
;;; - inputs/circum.lisp, c36, c37 and c38: "homeopatically" for "homeopathically".
;;; - src/test.lisp, do-tenses: the output labelled "Yes-no Passive" is the negative passive, and changes of
;;;    tense do not reach the conjuncts of a conjunction.
;;; - All of these are corrected in 2.4. With the right path c20 says "for their 11th straight victory", of
;;;    the Utah Jazz, so its expected sentence was changed from "for its"; those of c102, c103, c36, c37 and
;;;    c38 were corrected with the spelling.
