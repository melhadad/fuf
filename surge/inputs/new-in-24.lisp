;;; -*- Mode:Lisp; Syntax:Common-Lisp; Package: FUG5 -*-
;;; -----------------------------------------------------------------------
;;; File:         new-in-24.lisp
;;; Description:  Constructions that SURGE 2.2 could not say and SURGE 2.4 can
;;; Created:      31 Dec 2026
;;; Package:      FUG5
;;; -----------------------------------------------------------------------

(in-package "FUG5")

;; One entry for each construction, with how to write it, and a few examples.  surge24.lisp tests the
;; same constructions in many more combinations, and doc/update.2.4.md describes them.
;; before: what SURGE 2.2 did.
;; another way: what one had to write in 2.2.  It still works, and is tested by ...-workaround, but
;;    most of these inputs hide structure: what is packed in one word or in a list cannot be asked
;;    about, negated or moved.
;; What SURGE cannot say yet is in the list "Not yet in SURGE 2.4" of doc/update.2.4.md.


;;; ====================================================================================================
;;; wh-determiner: Questions with which, whose and how many + noun
;;; in 2.4: (interrogative yes) in the noun phrase under the scope gives which; next to it (possessive yes)
;;;    gives whose, (quantitative yes) how many or how much, and (partitive yes) which of the letters. In the
;;;    possessor it gives which nurse's letter. A preposition goes along: to which nurse. The same in embedded
;;;    questions, in questions about a role of another clause, and with whichever and however many
;;;    (code/mood.lisp, displaced-itself; code/np.lisp, question-word; code/types.lisp, asks).
;;; before: The question word replaces the whole constituent, so "which letter" can only be asked as one
;;;    canned word. "To which town" fails even so; "Which town did Ruth go to?" works with a scope on the np
;;;    inside the prepositional phrase of a lexical process.
;;; another way: (question-pronoun ((lex "which letter"))) on the constituent.

(def-test wh-determiner-which
  "Which letter did Ruth open?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter") (interrogative yes) (selective yes)))))))

(def-test wh-determiner-whose
  "Whose letter did Ruth open?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter") (interrogative yes) (possessive yes)))))))

(def-test wh-determiner-how-many
  "How many letters did Ruth open?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter") (interrogative yes) (quantitative yes)))))))

(def-test wh-determiner-of
  "Which of my letters did Ruth open?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common)
                       (lex "letter")
                       (interrogative yes)
                       (partitive yes)
                       (number plural)
                       (possessor ((cat personal-pronoun) (person first)))))))))

(def-test wh-determiner-mass
  "How much of Ruth's butter did Peter eat?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "eat")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat common)
                       (lex "butter")
                       (interrogative yes)
                       (quantitative yes)
                       (partitive yes)
                       (countable no)
                       (possessor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))))

(def-test wh-determiner-possessor
  "Which nurse's letter did Ruth open?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common)
                       (lex "letter")
                       (possessor ((cat common) (lex "nurse") (interrogative yes)))))))))

(def-test wh-determiner-recipient
  "To which nurse did Peter give the letter?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic possessor})
   (proc ((type composite) (relation-type possessive) (lex "give")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected {^ possessor})
            (possessed ((cat common) (lex "letter")))
            (possessor ((cat common) (lex "nurse") (interrogative yes) (animate yes)))))))

(def-test wh-determiner-long-distance
  "Which letter do you think Ruth opened?"
  ((cat clause)
   (mood wh)
   (tense present)
   (scope {^ partic phenomenon partic affected})
   (proc ((type mental) (lex "think") (object-clause that) (transitive yes)))
   (partic ((processor ((cat personal-pronoun) (person second)))
            (phenomenon ((cat clause)
                         (mood bound-nominal)
                         (binder ((lex "")))
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
                                  (affected ((cat common) (lex "letter") (interrogative yes)))))))))))

(def-test wh-determiner-embedded
  "Peter knows which letter Ruth opened."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood wh-nominal)
                         (tense past)
                         (scope {^ partic affected})
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
                                  (affected ((cat common) (lex "letter") (interrogative yes)))))))))))

(def-test wh-determiner-ever
  "Ruth opened however many letters Peter sent."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat clause)
                       (mood wh-ever-nominal)
                       (tense past)
                       (scope {^ partic affected})
                       (proc ((type material) (lex "send")))
                       (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
                                (affected ((cat common)
                                           (lex "letter")
                                           (interrogative yes)
                                           (degree +)
                                           (orientation +)
                                           (number plural)))))))))))

(def-test wh-determiner-workaround
  "Which letter did Ruth open?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((animate no) (question-pronoun ((lex "which letter")))))))))


;;; ====================================================================================================
;;; wh-degree: Questions with how + adjective or adverb: "How tired is Ruth?"
;;; in 2.4: Also in embedded questions: "I know how tired Ruth is" (code/mood.lisp, question-embedded).
;;; before: The question word replaces the whole constituent: "How is Ruth?"
;;; another way: (question-pronoun ((lex "how quickly"))) on the role.

(def-test wh-degree
  "How tired is Ruth?"
  ((cat clause)
   (mood wh)
   (scope {^ partic attribute})
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat ap) (lex "tired") (interrogative yes)))))))

(def-test wh-degree-adverb
  "How quickly did Ruth open the letter?"
  ((cat clause)
   (mood wh)
   (scope {^ circum manner})
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (circum ((manner ((cat adv) (lex "quickly") (interrogative yes)))))))

(def-test wh-degree-adverb-workaround
  "How quickly did Ruth open the letter?"
  ((cat clause)
   (mood wh)
   (scope {^ circum manner})
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (circum ((manner ((question-pronoun ((lex "how quickly")))))))))


;;; ====================================================================================================
;;; embedded-questions: A question inside a clause: "Peter knows who opened the letter"
;;; in 2.4: (mood wh-nominal) and (mood wh-ever-nominal), as subject, object, attribute, and after nouns,
;;;    adjectives and prepositions (code/mood.lisp).
;;; before: With (mood wh) in the clause and (object-clause wh) in proc it has the order of a question: "Peter
;;;    knows what did Ruth open."
;;; another way: (mood bound-nominal) with the question word as binder and (controlled {^ partic affected}).
;;;    Whether is a binder too, and needs nothing else.

(def-test embedded-questions
  "Peter knows who opened the letter."
  ((cat clause)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood wh-nominal)
                         (scope {^ partic agent})
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((animate yes))) (affected ((cat common) (lex "letter")))))))))))

(def-test embedded-questions-object
  "Peter knows what Ruth opened."
  ((cat clause)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood wh-nominal)
                         (scope {^ partic affected})
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
                                  (affected ((animate no)))))))))))

(def-test embedded-questions-workaround
  "Peter knows what Ruth opened."
  ((cat clause)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood bound-nominal)
                         (binder ((lex "what")))
                         (controlled {^ partic affected})
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
                                  (affected ((animate no)))))))))))


;;; ====================================================================================================
;;; wh-infinitive: An embedded question with an infinitive: "Ruth knows which letter to open."
;;; in 2.4: (mood wh-infinitive) with a scope and (controlled {^ partic agent}): which letter, whose letter or
;;;    how many letters to open, what to do, how, where and when, "to which nurse", and after a noun, an
;;;    adjective or a preposition (code/mood.lisp, scoped-question; code/types.lisp, wh-infinitive).
;;; before: The question words are one canned binder, as whether is in "whether to open the letter".
;;; another way: The question words as binder of a to-infinitive, and (gap yes) in what they ask for.

(def-test wh-infinitive
  "Ruth knows which letter to open."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (phenomenon ((cat clause)
                         (mood wh-infinitive)
                         (scope {^ partic affected})
                         (controlled {^ partic agent})
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((index {^4 processor index})))
                                  (affected ((cat common) (lex "letter") (interrogative yes)))))))))))

(def-test wh-infinitive-how
  "Ruth knows how to open the letter."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (phenomenon ((cat clause)
                         (mood wh-infinitive)
                         (scope {^ circum manner})
                         (controlled {^ partic agent})
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((index {^4 processor index})))
                                  (affected ((cat common) (lex "letter")))))
                         (circum ((manner ((cat adv)))))))))))

(def-test wh-infinitive-recipient
  "Ruth knows to which nurse to give the letter."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (phenomenon ((cat clause)
                         (mood wh-infinitive)
                         (scope {^ partic possessor})
                         (controlled {^ partic agent})
                         (proc ((type composite) (relation-type possessive) (lex "give")))
                         (partic ((agent ((index {^4 processor index})))
                                  (affected {^ possessor})
                                  (possessed ((cat common) (lex "letter")))
                                  (possessor ((cat common)
                                              (lex "nurse")
                                              (interrogative yes)
                                              (animate yes)))))))))))

(def-test wh-infinitive-noun
  "The question of which letter to open."
  ((cat common)
   (lex "question")
   (qualifier ((cat pp)
               (prep ((lex "of")))
               (np ((cat clause)
                    (mood wh-infinitive)
                    (scope {^ partic affected})
                    (controlled {^ partic agent})
                    (proc ((type material) (lex "open")))
                    (partic ((agent ((animate yes)))
                             (affected ((cat common) (lex "letter") (interrogative yes)))))))))))

(def-test wh-infinitive-workaround
  "Ruth knows which letter to open."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (phenomenon ((cat clause)
                         (mood to-infinitive)
                         (binder ((lex "which letter")))
                         (controlled {^ partic agent})
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((index {^4 processor index})))
                                  (affected ((cat common) (lex "letter") (gap yes)))))))))))


;;; ====================================================================================================
;;; clause-as-complement: A clause after be: "The problem is that...", "The plan is to..."
;;; in 2.4: Clauses with that, to and -ing, and embedded questions (code/clause.lisp, subj-comp-cat).
;;; before: As identifier the clause comes first: "That Ruth is tired is the problem."
;;; another way: A list with one item.

(def-test clause-as-complement
  "The problem is that Ruth is tired."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common) (lex "problem")))
            (attribute ((cat clause)
                        (mood bound-nominal)
                        (proc ((type ascriptive)))
                        (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
                                 (attribute ((cat ap) (lex "tired")))))))))))

(def-test clause-as-complement-workaround
  "The problem is that Ruth is tired."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common) (lex "problem")))
            (attribute ((cat list)
                        (distinct ~(((cat clause)
                                     (mood bound-nominal)
                                     (proc ((type ascriptive)))
                                     (partic ((carrier ((cat proper)
                                                        (animate yes)
                                                        (gender feminine)
                                                        (lex "Ruth")))
                                              (attribute ((cat ap) (lex "tired"))))))))))))))


;;; ====================================================================================================
;;; clause-after-noun: A clause that says what a noun is: "the fact that Ruth opened the letter"
;;; in 2.4: Also "the question who opened it" (code/np.lisp, alt clausal-qualifier).
;;; before: With (mood bound-nominal) the noun phrase does not unify.
;;; another way: A list with one item.

(def-test clause-after-noun
  "The fact that Ruth opened the letter."
  ((cat common)
   (lex "fact")
   (qualifier ((cat clause)
               (mood bound-nominal)
               (tense past)
               (proc ((type material) (lex "open")))
               (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
                        (affected ((cat common) (lex "letter")))))))))

(def-test clause-after-noun-workaround
  "The question whether Ruth opened the letter."
  ((cat common)
   (lex "question")
   (qualifier ((cat list)
               (distinct ~(((cat clause)
                            (mood bound-nominal)
                            (binder ((lex "whether")))
                            (tense past)
                            (proc ((type material) (lex "open")))
                            (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
                                     (affected ((cat common) (lex "letter"))))))))))))


;;; ====================================================================================================
;;; participle-as-subject: An -ing clause as subject of be: "Opening the letter was a mistake."
;;; in 2.4: The mood of the subject in the input decides (code/transitivity.lisp, alt be-attributive-subject).
;;; before: Only infinitives are allowed as subject of be.
;;; another way: A list with one item.

(def-test participle-as-subject
  "Opening the letter was a mistake."
  ((cat clause)
   (tense past)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat clause)
                      (mood present-participle)
                      (proc ((type material) (lex "open")))
                      (partic ((affected ((cat common) (lex "letter")))))))
            (attribute ((cat common) (definite no) (lex "mistake")))))))

(def-test participle-as-subject-workaround
  "Opening the letter was a mistake."
  ((cat clause)
   (tense past)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat list)
                      (distinct ~(((cat clause)
                                   (mood present-participle)
                                   (proc ((type material) (lex "open")))
                                   (partic ((affected ((cat common) (lex "letter"))))))))))
            (attribute ((cat common) (definite no) (lex "mistake")))))))


;;; ====================================================================================================
;;; contractions: Contractions: didn't, she's, won't
;;; in 2.4: Contractions are the default: "Ruth didn't open it", "She's tired", "Who's opened it?", "Ruth
;;;    can't sleep". (formality formal) gives the full forms, and "cannot" (src/linearize3.lisp; the forms are
;;;    in *contractions* in src/lexicon.lisp).
;;; before: SURGE always says the full forms.

(def-test contractions
  "Ruth didn't open the letter."
  ((cat clause)
   (tense past)
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))


;;; ====================================================================================================
;;; names-with-modifiers: Names with an adjective, a relative clause or a possessor
;;; in 2.4: Describer, classifier, qualifier, possessor, distance, status, ordinal and cardinal. A relative
;;;    clause after a name is not restrictive unless the input says so (code/np.lisp, proper-type).
;;; before: "The young Mozart", "the Ruth I know", "Ruth, who opened the letter," need the name as a common
;;;    noun.
;;; another way: (cat common) (determiner none) with the name as lex; without (determiner none) for "the young
;;;    Mozart".

(def-test names-with-modifiers
  "Ruth, who won, slept."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper)
                    (animate yes)
                    (lex "Ruth")
                    (qualifier ((cat clause)
                                (mood relative)
                                (restrictive no)
                                (scope {^ partic agent})
                                (tense past)
                                (proc ((type material) (effective no) (lex "win")))
                                (partic ((agent ((animate yes)))))))))))))

(def-test names-with-modifiers-adjective
  "The young Mozart slept."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (lex "Mozart") (describer ((lex "young")))))))))

(def-test names-with-modifiers-possessor
  "Peter's Ruth slept."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper)
                    (animate yes)
                    (lex "Ruth")
                    (possessor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))))))

(def-test names-with-modifiers-adjective-workaround
  "The young Mozart slept."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat common) (animate yes) (lex "Mozart") (describer ((cat adj) (lex "young")))))))))


;;; ====================================================================================================
;;; same-role-twice: Two adverbials with the same role: "on Monday at noon", "in Paris in a cafe"
;;; in 2.4: For time and location: time2 as in 2.3, and location2. Both adverbials need (position end), or the
;;;    second one goes to the front (code/adverbial.lisp).
;;; before: The second one needs another role, which is often a wrong one.
;;; another way: A list of phrases under the role, which question words and positions then treat as one.

(def-test same-role-twice
  "Ruth slept on Monday at noon."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat pp) (position end) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))
            (time2 ((cat pp)
                    (position end)
                    (prep ((lex "at")))
                    (np ((cat common) (determiner none) (lex "noon")))))))))

(def-test same-role-twice-location
  "Ruth slept in a tent in the garden."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((location ((cat pp)
                       (position end)
                       (prep ((lex "in")))
                       (np ((cat common) (definite no) (lex "tent")))))
            (location2 ((cat pp) (position end) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))))))

(def-test same-role-twice-workaround
  "Ruth slept on Monday at noon."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat list)
                   (distinct ~(((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday"))))
                               ((cat pp)
                                (prep ((lex "at")))
                                (np ((cat common) (determiner none) (lex "noon"))))))))))))


;;; ====================================================================================================
;;; adverbial-order: The order of adverbials at the end of the clause cannot be chosen
;;; in 2.4: A path in the clause puts a role of circum in a place: (end-adverbial-1 {^ circum time}). There
;;;    are places in front, at the end and in the middle; mid-adverbial, before the object, is new. The other
;;;    roles take the places that are free (code/adverbial.lisp, THE PLACES OF ADVERBIALS).
;;; before: Always "in the kitchen yesterday", never "yesterday in the kitchen". After an object clause the
;;;    adverbial seems to belong to that clause: "Peter told Ruth that Bo slept yesterday."

(def-test adverbial-order
  "Ruth slept yesterday in the kitchen."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat adv) (lex "yesterday")))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "kitchen")))))))
   (end-adverbial-1 {^ circum time})
   (end-adverbial-2 {^ circum location})))

(def-test adverbial-order-front
  "On Monday, in the kitchen, Ruth slept."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "kitchen")))))))
   (front-adverbial-1 {^ circum time})
   (front-adverbial-2 {^ circum location})))

(def-test adverbial-order-mid
  "Peter told Ruth yesterday that Bo left."
  ((cat clause)
   (tense past)
   (proc ((type verbal) (lex "tell")))
   (partic ((sayer ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (addressee ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (verbalization ((cat clause)
                            (tense past)
                            (proc ((type material) (effective no) (lex "leave")))
                            (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Bo")))))))))
   (circum ((time ((cat adv) (lex "yesterday")))))
   (mid-adverbial {^ circum time})))


;;; ====================================================================================================
;;; one-of-them: A part of a pronoun or a name: "one of them", "the rest of us", "half of Paris"
;;; in 2.4: See code/np.lisp, partitive.
;;; before: The whole in a (cat partitive) is a common noun or a measure. With a pronoun SURGE searches until
;;;    the limit.
;;; another way: The pronoun as a common noun: (lex "them") (determiner none).

(def-test one-of-them-open
  "One of them is open."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat partitive)
                      (part ((cat common) (definite no) (cardinal ((value 1)))))
                      (part-of ((cat personal-pronoun) (number plural)))))
            (attribute ((cat ap) (lex "open")))))))

(def-test one-of-them-rest
  "The rest of us."
  ((cat partitive)
   (part ((cat common) (lex "rest")))
   (part-of ((cat personal-pronoun) (person first) (number plural)))))

(def-test one-of-them-name
  "Half of Paris."
  ((cat partitive)
   (part ((cat fraction) (num 1) (den 2) (digit no)))
   (part-of ((cat proper) (lex "Paris")))))

(def-test one-of-them-these
  "Two of these."
  ((cat partitive)
   (part ((cat common) (definite no) (cardinal ((value 2)))))
   (part-of ((cat demonstrative-pronoun) (number plural) (distance near)))))

(def-test one-of-them-workaround
  "One of them is open."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat partitive)
                      (part ((cat common) (definite no) (cardinal ((value 1)))))
                      (part-of ((cat common) (lex "them") (determiner none)))))
            (attribute ((cat ap) (lex "open")))))))


;;; ====================================================================================================
;;; one-of-whom: Relative clauses that start with more than the pronoun: "the nurses, one of whom slept"
;;; in 2.4: (cat relative-pronoun) as part-of, in the np of a qualifier, or as possessor, also in a
;;;    prepositional phrase: "in the garden of which" (code/mood.lisp, relative; code/types.lisp,
;;;    relative-part).
;;; before: Only a preposition or whose and its noun can stand in front with the pronoun.
;;; another way: A list with one item, whose clause has one of whom as binder.

(def-test one-of-whom
  "The nurses, one of whom opened the letter."
  ((cat common)
   (lex "nurse")
   (number plural)
   (animate yes)
   (qualifier ((cat clause)
               (mood relative)
               (restrictive no)
               (scope {^ partic agent})
               (tense past)
               (proc ((type material) (lex "open")))
               (partic ((agent ((cat partitive)
                                (part ((cat common) (definite no) (cardinal ((value 1)))))
                                (part-of ((cat relative-pronoun)))))
                        (affected ((cat common) (lex "letter")))))))))

(def-test one-of-whom-recipient
  "The nurses, to two of whom Peter offered the letter."
  ((cat common)
   (lex "nurse")
   (number plural)
   (animate yes)
   (qualifier ((cat clause)
               (mood relative)
               (restrictive no)
               (scope {^ partic possessor})
               (tense past)
               (proc ((type composite) (relation-type possessive) (lex "offer")))
               (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
                        (affected {^ possessor})
                        (possessed ((cat common) (lex "letter")))
                        (possessor ((cat partitive)
                                    (part ((cat common) (definite no) (cardinal ((value 2)))))
                                    (part-of ((cat relative-pronoun)))))))))))

(def-test one-of-whom-qualifier
  "The letter, the author of which slept."
  ((cat common)
   (lex "letter")
   (qualifier ((cat clause)
               (mood relative)
               (restrictive no)
               (scope {^ partic agent})
               (tense past)
               (proc ((type material) (effective no) (lex "sleep")))
               (partic ((agent ((cat common)
                                (lex "author")
                                (animate yes)
                                (qualifier ((np ((cat relative-pronoun)))))))))))))

(def-test one-of-whom-likes
  "An experience the likes of which you have never seen."
  ((cat common)
   (lex "experience")
   (definite no)
   (qualifier ((cat clause)
               (formality formal)
               (mood relative)
               (scope {^ partic phenomenon})
               (tense present-perfect)
               (adverb ((lex "never")))
               (proc ((type mental) (lex "see")))
               (partic ((processor ((cat personal-pronoun) (person second)))
                        (phenomenon ((cat common)
                                     (lex "like")
                                     (number plural)
                                     (qualifier ((np ((cat relative-pronoun)))))))))))))

(def-test one-of-whom-workaround
  "The nurses, one of whom opened the letter."
  ((cat common)
   (lex "nurse")
   (number plural)
   (qualifier ((cat list)
               (punctuation ((before ",")))
               (distinct ~(((cat clause)
                            (mood bound-nominal)
                            (binder ((lex "one of whom")))
                            (controlled {^ partic agent})
                            (tense past)
                            (proc ((type material) (lex "open")))
                            (partic ((agent ((animate yes))) (affected ((cat common) (lex "letter"))))))))))))


;;; ====================================================================================================
;;; clefts: Clefts: "It was Ruth who opened the letter"
;;; in 2.4: (cleft ((on {^2 partic agent}))) moves a participant or an adverbial of the clause; tense,
;;;    polarity and modality in cleft are those of "it was". With (type wh): "What Ruth opened was the letter"
;;;    (code/cleft.lisp).
;;; before: A cleft has to be built by hand as an equative clause with a relative clause on the noun.
;;; another way: An equative clause, with it as identified.

(def-test clefts
  "It was Ruth who opened the letter."
  ((cat clause)
   (tense past)
   (cleft ((on {^2 partic agent})))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test clefts-object
  "It wasn't the letter that Ruth opened."
  ((cat clause)
   (tense past)
   (cleft ((on {^2 partic affected}) (polarity negative)))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test clefts-time
  "It was on Monday that Ruth opened the letter."
  ((cat clause)
   (tense past)
   (cleft ((on {^2 circum time})))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat basic-proper) (lex "Monday")))))))))

(def-test clefts-question
  "Was it Ruth who opened the letter?"
  ((cat clause)
   (mood yes-no)
   (tense past)
   (cleft ((on {^2 partic agent})))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test clefts-wh
  "What Ruth opened was the letter."
  ((cat clause)
   (tense past)
   (cleft ((on {^2 partic affected}) (type wh)))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test clefts-workaround
  "It was Ruth who opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type ascriptive) (mode equative)))
   (partic ((identified ((cat personal-pronoun) (gender neuter)))
            (identifier ((cat common)
                         (determiner none)
                         (animate yes)
                         (lex "Ruth")
                         (qualifier ((cat clause)
                                     (mood relative)
                                     (restrictive yes)
                                     (scope {^ partic agent})
                                     (tense past)
                                     (proc ((type material) (lex "open")))
                                     (partic ((agent ((animate yes)))
                                              (affected ((cat common) (lex "letter")))))))))))))


;;; ====================================================================================================
;;; topicalization: A fronted object: "This letter, Ruth opened."
;;; in 2.4: (topic ((on {^2 partic affected}))) moves a participant or a role of pred-modif before the
;;;    subject, also out of a clause below (code/topic.lisp).
;;; before: No way to say it with the participant in partic.
;;; another way: The noun phrase itself in front-adverbial-1, with a comma, and no affected in partic.

(def-test topicalization
  "This letter, Ruth opened."
  ((cat clause)
   (tense past)
   (topic ((on {^2 partic affected})))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))))

(def-test topicalization-embedded
  "The letter, Ruth wants to open."
  ((cat clause)
   (tense present)
   (topic ((on {^2 partic phenomenon partic affected})))
   (proc ((type mental) (lex "want")))
   (partic ((processor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (phenomenon ((cat clause)
                         (mood to-infinitive)
                         (controlled {^ partic agent})
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((index {^4 processor index})))
                                  (affected ((cat common) (lex "letter")))))))))))

(def-test topicalization-workaround
  "This letter, Ruth opened."
  ((cat clause)
   (tense past)
   (front-adverbial-1 ((cat common) (distance near) (lex "letter") (punctuation ((after ",")))))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))


;;; ====================================================================================================
;;; inversion: Inversion after a place, never, so and nor: "On the table was a letter", "So did Peter"
;;; in 2.4: (inversion yes) with a place in front: "On the table was a letter". After a negative phrase or one
;;;    with only in front it needs no feature: "Never has Ruth opened the letter". The focusing adverb so with
;;;    (verb-phrase-ellipsis yes): "So did Peter", "Neither did Peter" (code/inversion.lisp).
;;; before: Only a trick with a list works for a place with be; "So did Peter" cannot be said.
;;; another way: Place with be: an equative clause whose identified is a list with the prepositional phrase.

(def-test inversion
  "On the table was a letter."
  ((cat clause)
   (tense past)
   (inversion yes)
   (topic ((on {^2 partic location})))
   (proc ((type spatial)))
   (partic ((located ((cat common) (definite no) (lex "letter")))
            (location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))))

(def-test inversion-never
  "Never has Ruth opened the letter."
  ((cat clause)
   (tense present-perfect)
   (front-adverbial-1 ((cat adv) (lex "never")))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test inversion-only
  "Only on Monday did Ruth open the letter."
  ((cat clause)
   (tense past)
   (front-adverbial-1 {^ circum time})
   (focusing-1 ((lex "only") (on {^2 circum time})))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat basic-proper) (lex "Monday")))))))))

(def-test inversion-so
  "So did Peter."
  ((cat clause)
   (tense past)
   (verb-phrase-ellipsis yes)
   (focusing-1 ((lex "so") (on {^2 partic agent})))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))))

(def-test inversion-workaround
  "On the table was a letter."
  ((cat clause)
   (tense past)
   (proc ((type ascriptive) (mode equative)))
   (partic ((identified ((cat list)
                         (distinct ~(((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table"))))))))
            (identifier ((cat common) (definite no) (lex "letter")))))))


;;; ====================================================================================================
;;; focusing-adverbs: Only, even, also with one constituent: "Only Ruth opened the letter."
;;; in 2.4: adverb on noun phrases, names and partitives, before the determiner: "almost all the letters"
;;;    (code/np.lisp).
;;; before: The adverb and the noun phrase have to be packed in a list, which hides the noun phrase from
;;;    questions and agreement. A prepositional phrase takes the adverb in its preposition: (prep ((lex "in")
;;;    (adverb ((lex "only"))))).
;;; another way: A list of the adverb and the noun phrase.

(def-test focusing-adverbs
  "Only Ruth opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth") (adverb ((lex "only")))))
            (affected ((cat common) (lex "letter")))))))

(def-test focusing-adverbs-partitive
  "Only two of the letters are open."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat partitive)
                      (part ((cat common) (definite no) (cardinal ((value 2)))))
                      (part-of ((cat common) (lex "letter") (number plural)))
                      (adverb ((lex "only")))))
            (attribute ((cat ap) (lex "open")))))))

(def-test focusing-adverbs-workaround
  "Only Ruth opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat list)
                    (distinct ~(((cat adv) (lex "only"))
                                ((cat proper) (animate yes) (gender feminine) (lex "Ruth"))))))
            (affected ((cat common) (lex "letter")))))))


;;; ====================================================================================================
;;; focus-at-distance: What a focusing adverb is on, next to it or not: "I just wanted a quick look at the draft."
;;; in 2.4: focusing-1, focusing-2 and focusing-3 in the clause, the widest scope first, each with lex, on
;;;    (the path) and if wanted place and under-negation. Too becomes either in a negative clause. What cannot
;;;    be said as it is given fails (code/focusing.lisp).
;;; before: The adverb of the clause says where the word stands and not what it focuses on. The sentence is
;;;    right only as long as the voice, the negation and the auxiliaries are not changed: in the passive "The
;;;    letter was only opened by Ruth" the focus is no longer the letter.
;;; another way: (adverb ((lex "only"))) in the clause, or in the noun phrase, with the place chosen in the
;;;    input.

(def-test focus-at-distance
  "Ruth only opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "only") (on {^2 partic affected})))))

(def-test focus-at-distance-passive
  "Only the letter was opened by Ruth."
  ((cat clause)
   (tense past)
   (focus {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "only") (on {^2 partic affected})))))

(def-test focus-at-distance-two
  "Ruth just didn't even open the letter."
  ((cat clause)
   (tense past)
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "just") (on {^2 proc}) (under-negation no)))
   (focusing-2 ((lex "even") (on {^2 proc})))))

(def-test focus-at-distance-workaround
  "Ruth only opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (adverb ((lex "only")))))


;;; ====================================================================================================
;;; approximate-numbers: Approximate numbers and ranges: about twenty, two or three, 10 to 15
;;; in 2.4: Numbers up to ten are said in words and others in digits, also in one range: "ten to 15". (digit
;;;    yes) in the first one gives "10 to 15" (code/gr-modular.lisp, code/np.lisp).
;;; before: "About 20" is a compound cardinal with an adverb, but not "about twenty": in words the search does
;;;    not end. Ranges can be conjoined cardinals, but the noun stays singular: "Two or three letter."
;;; another way: (cardinal ((lex "about twenty"))).

(def-test approximate-numbers
  "About twenty letters."
  ((cat common)
   (number plural)
   (definite no)
   (lex "letter")
   (cardinal ((cat compound-cardinal) (value 20) (digit no) (adverb ((lex "about")))))))

(def-test approximate-numbers-range
  "Two or three letters."
  ((cat common)
   (definite no)
   (lex "letter")
   (cardinal ((complex conjunction)
              (conjunction ((lex "or")))
              (distinct ~(((cat cardinal) (value 2)) ((cat cardinal) (value 3))))))))

(def-test approximate-numbers-workaround
  "About twenty letters."
  ((cat common) (number plural) (definite no) (lex "letter") (cardinal ((lex "about twenty")))))


;;; ====================================================================================================
;;; correlatives: Either...or, neither...nor, both...and, not only...but also
;;; in 2.4: (pre-conj ((lex "either"))) in every conjunction; "not only" with (conjunction ((lex "but also")))
;;;    (code/complex.lisp).
;;; before: The first word has to go into the name of the first conjunct.
;;; another way: The first word as part of the first name: (lex "either Ruth").

(def-test correlatives
  "Either Ruth or Peter opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common)
                    (complex conjunction)
                    (number singular)
                    (pre-conj ((lex "either")))
                    (conjunction ((lex "or")))
                    (distinct ~(((cat proper) (animate yes) (gender feminine) (lex "Ruth"))
                                ((cat proper) (animate yes) (gender masculine) (lex "Peter"))))))
            (affected ((cat common) (lex "letter")))))))

(def-test correlatives-workaround
  "Either Ruth or Peter opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common)
                    (complex conjunction)
                    (number singular)
                    (conjunction ((lex "or")))
                    (distinct ~(((cat proper) (lex "either Ruth"))
                                ((cat proper) (animate yes) (gender masculine) (lex "Peter"))))))
            (affected ((cat common) (lex "letter")))))))


;;; ====================================================================================================
;;; gerund-after-noun: A noun with preposition and -ing: "the idea of opening the letter"
;;; in 2.4: A clause as np of a prepositional phrase, everywhere (code/gr-modular.lisp, alt prep-object).
;;; before: The clause is not accepted with a binder as qualifier.
;;; another way: A list with one item.

(def-test gerund-after-noun
  "The idea of opening the letter."
  ((cat common)
   (lex "idea")
   (qualifier ((cat pp)
               (prep ((lex "of")))
               (np ((cat clause)
                    (mood present-participle)
                    (proc ((type material) (lex "open")))
                    (partic ((affected ((cat common) (lex "letter")))))))))))

(def-test gerund-after-noun-workaround
  "The idea of opening the letter."
  ((cat common)
   (lex "idea")
   (qualifier ((cat list)
               (distinct ~(((cat clause)
                            (mood present-participle)
                            (binder ((lex "of")))
                            (proc ((type material) (lex "open")))
                            (partic ((affected ((cat common) (lex "letter"))))))))))))


;;; ====================================================================================================
;;; adjective-for-to: "It is easy for Peter to open the letter"
;;; in 2.4: Also embedded questions, noun phrases and adverbs. A complement that cannot be said makes the
;;;    clause fail (code/gr-modular.lisp, degree-phrase).
;;; before: An adjective takes to-infinitives, -ing clauses and that-clauses. With another mood its phrase
;;;    does not unify, and SURGE goes on without it: "It is." Nothing says that a constituent was lost.
;;; another way: The clause in circum, as a purpose without a binder.

(def-test adjective-for-to
  "It is easy for Peter to open the letter."
  ((cat clause)
   (formality formal)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat personal-pronoun) (gender neuter)))
            (attribute ((cat ap)
                        (lex "easy")
                        (qualifier ((cat clause)
                                    (mood for-to-infinitive)
                                    (proc ((type material) (lex "open")))
                                    (partic ((agent ((cat proper)
                                                     (animate yes)
                                                     (gender masculine)
                                                     (lex "Peter")))
                                             (affected ((cat common) (lex "letter")))))))))))))

(def-test adjective-for-to-workaround
  "It is easy for Peter to open the letter."
  ((cat clause)
   (formality formal)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat personal-pronoun) (gender neuter))) (attribute ((cat ap) (lex "easy")))))
   (circum ((purpose ((cat clause)
                      (mood for-to-infinitive)
                      (binder none)
                      (proc ((type material) (lex "open")))
                      (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
                               (affected ((cat common) (lex "letter")))))))))))


;;; ====================================================================================================
;;; prepositional-passive: The passive of a verb with a preposition: "The letter was looked at by Ruth."
;;; in 2.4: The input is the same in both voices, with (voice passive) or with focus on the phrase or its np.
;;;    Also for other types of process, for the third participant ("The letter was taken care of") and for
;;;    adverbials ("This bed was slept in"), these two only with focus (code/passive.lisp).
;;; before: A lexical process whose second participant is a prepositional phrase fails in the passive.
;;; another way: The preposition as (particle "at") in proc and the noun phrase alone as participant. In the
;;;    active the same FD gives "Ruth looked the letter at", so the two voices need different FDs.

(def-test prepositional-passive
  "The letter was looked at by Ruth."
  ((cat clause)
   (tense past)
   (proc ((type lexical)
          (lex "look")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter")))))))))

(def-test prepositional-passive-workaround
  "The letter was looked at by Ruth."
  ((cat clause)
   (tense past)
   (proc ((type lexical)
          (lex "look")
          (voice passive)
          (particle "at")
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat common) (lex "letter")))))))


;;; ====================================================================================================
;;; particle-order: A particle before the object: "Ruth picked up the letter."
;;; in 2.4: (particle-position front), as in 2.3. A pronoun stays before the particle, and a clause always
;;;    follows it. After the object is still the default (code/clause.lisp, particle-position).
;;; before: (particle "up") goes after the object: "picked the letter up". That is wrong with a long object.
;;; another way: The verb as "pick up" does not inflect; a list of the adverb and the object works.

(def-test particle-order
  "Ruth picked up the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "pick") (particle "up") (particle-position front)))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test particle-order-workaround
  "Ruth picked up the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "pick")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat list) (distinct ~(((cat adv) (lex "up")) ((cat common) (lex "letter"))))))))))


;;; ====================================================================================================
;;; direct-speech: Direct speech with quotation marks
;;; in 2.4: (quoted yes) in the verbalization or phenomenon, (position front) in it, (verb-fronted yes) on the
;;;    clause, and (cat utterance) for a quotation in two parts (code/clause.lisp, quotation).
;;; before: It has to be a conjunction of two clauses with a colon, so the quote is no participant, and it
;;;    comes out as "Ruth said:``the letter is open''."

(def-test direct-speech
  "Ruth said, ``The letter is open.''"
  ((cat clause)
   (tense past)
   (proc ((type verbal) (lex "say")))
   (partic ((sayer ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (verbalization ((cat clause)
                            (quoted yes)
                            (mood declarative)
                            (proc ((type ascriptive)))
                            (partic ((carrier ((cat common) (lex "letter")))
                                     (attribute ((cat ap) (lex "open")))))))))))

(def-test direct-speech-front
  "``The letter is open,'' said Ruth."
  ((cat clause)
   (tense past)
   (verb-fronted yes)
   (proc ((type verbal) (lex "say")))
   (partic ((sayer ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (verbalization ((cat clause)
                            (quoted yes)
                            (position front)
                            (mood declarative)
                            (proc ((type ascriptive)))
                            (partic ((carrier ((cat common) (lex "letter")))
                                     (attribute ((cat ap) (lex "open")))))))))))


;;; ====================================================================================================
;;; measured-adjectives: A measure before an adjective: "three years old", "two meters long"
;;; in 2.4: A measure as modifier, with its plural (code/gr-modular.lisp, degree-phrase).
;;; before: A measure is accepted as classifier only, and is singular there, as in "a three year old bridge":
;;;    "Ruth is three year old."
;;; another way: (modifier ((cat adv) (lex "three years"))).

(def-test measured-adjectives
  "Ruth is three years old."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat ap)
                        (lex "old")
                        (modifier ((cat measure) (quantity ((value 3))) (unit ((lex "year")))))))))))

(def-test measured-adjectives-workaround
  "Ruth is three years old."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat ap) (lex "old") (modifier ((cat adv) (lex "three years")))))))))


;;; ====================================================================================================
;;; modified-adverbs: Adverbs with a modifier: "very slowly", "more slowly than Peter"
;;; in 2.4: (cat adv) has the modifiers, comparative, superlative and qualifier of adjectives: "much faster
;;;    than Peter" (code/gr-modular.lisp, degree-phrase).
;;; before: The modifier is dropped without a warning: "Ruth sleeps slowly."
;;; another way: (lex "very slowly").

(def-test modified-adverbs
  "Ruth ran very slowly."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "run")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((manner ((cat adv) (lex "slowly") (modifier ((cat adv) (lex "very")))))))))

(def-test modified-adverbs-workaround
  "Ruth ran very slowly."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "run")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((manner ((cat adv) (lex "very slowly")))))))


;;; ====================================================================================================
;;; verb-phrase-ellipsis: "Peter did too", "Ruth can, but Peter can't"
;;; in 2.4: (verb-phrase-ellipsis yes) in any clause, only if the input asks for it. Said are the subject, the
;;;    auxiliaries (do if there is none), to in an infinitive, the main verb be, the adverbs and circum. Too
;;;    is best given as a focusing adverb on the subject: it becomes either in a negative clause
;;;    (code/clause.lisp).
;;; before: The auxiliary that stands for the clause has to be faked as a verb.

(def-test verb-phrase-ellipsis
  "Ruth slept and Peter did too."
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth"))))))
               ((cat clause)
                (tense past)
                (verb-phrase-ellipsis yes)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
                (circum ((addition ((cat adv) (lex "too"))))))))))

(def-test verb-phrase-ellipsis-can
  "Ruth can, but Peter can't."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "but") (punctuation ((before ",")))))
   (distinct ~(((cat clause)
                (epistemic-modality "can")
                (verb-phrase-ellipsis yes)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth"))))))
               ((cat clause)
                (epistemic-modality "can")
                (polarity negative)
                (verb-phrase-ellipsis yes)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter"))))))))))

(def-test verb-phrase-ellipsis-either
  "Peter didn't either."
  ((cat clause)
   (tense past)
   (polarity negative)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "too") (on {^2 partic agent})))))

(def-test verb-phrase-ellipsis-to
  "Peter doesn't want to."
  ((cat clause)
   (tense present)
   (polarity negative)
   (proc ((type mental) (lex "want")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood to-infinitive)
                         (controlled {^ partic agent})
                         (verb-phrase-ellipsis yes)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((index {^4 processor index})))
                                  (affected ((cat common) (lex "letter")))))))))))


;;; ====================================================================================================
;;; such-a: Such a, what a
;;; in 2.4: With the adverb of focusing-adverbs (code/np.lisp).
;;; before: Such can be a describer in the plural: "Such letters." In the singular the article comes first.
;;;    (Every is no gap: (total +) gives each, and (determiner ((det ((lex "every"))))) next to it gives
;;;    every.)
;;; another way: None in the singular.

(def-test such-a
  "Such a letter."
  ((cat common) (definite no) (lex "letter") (adverb ((lex "such")))))

(def-test such-a-what
  "What a beautiful garden!"
  ((cat common)
   (definite no)
   (lex "garden")
   (describer ((lex "beautiful")))
   (adverb ((lex "what")))
   (end-punctuation "!")))

(def-test such-a-every-workaround
  "Every letter."
  ((cat common) (lex "letter") (total +) (determiner ((det ((lex "every")))))))


;;; ====================================================================================================
;;; parentheticals: Words between commas inside the clause: "Ruth, however, slept."
;;; in 2.4: position in a relater (middle, after-auxiliary, end), and the role comment: "Ruth, I think,
;;;    slept." (code/parenthetical.lisp).
;;; before: However and of course can stand in front only.
;;; another way: In front: (relaters ((time ((cat adv) (lex "however"))))).

(def-test parentheticals
  "Ruth, however, slept."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (relaters ((time ((cat adv) (lex "however") (position middle)))))))

(def-test parentheticals-front-workaround
  "However, Ruth slept."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (relaters ((time ((cat adv) (lex "however")))))))


;;; ====================================================================================================
;;; wh-ever: Whoever, whatever, wherever
;;; in 2.4: (mood wh-ever-nominal) (code/mood.lisp).
;;; before: Only through a binder.
;;; another way: (mood bound-nominal) (binder ((lex "whoever"))) (controlled {^ partic agent}).

(def-test wh-ever
  "Peter helps whoever sleeps."
  ((cat clause)
   (proc ((type mental) (lex "help")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood wh-ever-nominal)
                         (scope {^ partic agent})
                         (proc ((type material) (effective no) (lex "sleep")))
                         (partic ((agent ((animate yes)))))))))))

(def-test wh-ever-workaround
  "Peter helps whoever sleeps."
  ((cat clause)
   (proc ((type mental) (lex "help")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood bound-nominal)
                         (binder ((lex "whoever")))
                         (controlled {^ partic agent})
                         (proc ((type material) (effective no) (lex "sleep")))
                         (partic ((agent ((animate yes)))))))))))


;;; ====================================================================================================
;;; tag-questions: Tag questions: "Ruth slept, didn't she?"
;;; in 2.4: (tag yes) has the opposite polarity, (tag same) the same, and (tag ((lex "right"))) is any words;
;;;    also after a command. The auxiliary and the pronoun follow from the clause (code/mood.lisp).
;;; before: No way to say it.

(def-test tag-questions
  "Ruth slept, didn't she?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test tag-questions-negative
  "The letter wasn't opened by Ruth, was it?"
  ((cat clause)
   (tense past)
   (polarity negative)
   (tag yes)
   (focus {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tag-questions-same
  "Ruth slept, did she?"
  ((cat clause)
   (tense past)
   (tag same)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test tag-questions-words
  "Ruth slept, right?"
  ((cat clause)
   (tense past)
   (tag ((lex "right")))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))


;;; ====================================================================================================
;;; vocatives: Vocatives, answers and interjections: "Yes, Ruth slept", "Peter, open the letter."
;;; in 2.4: As in 2.3; the addressee can also be at the end: "Open the letter, Ruth" (code/clause.lisp).
;;; before: They have to be adverbials in front.
;;; another way: (circum ((manner ((cat adv) (lex "yes") (position front))))).

(def-test vocatives
  "Yes, Ruth slept."
  ((cat clause)
   (tense past)
   (response ((lex "yes")))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test vocatives-workaround
  "Yes, Ruth slept."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((manner ((cat adv) (lex "yes") (position front)))))))


;;; ====================================================================================================
;;; conjunction-modifiers: Something said about a whole conjunction: "Ruth and Peter, who opened the letter, ..."
;;; in 2.4: qualifier in a conjunction or an apposition of noun phrases (code/complex.lisp, modifiers-of-all).
;;;    What belongs in the members (possessor, describer, cardinal ...) does not unify; it is no longer left
;;;    out.
;;; before: A describer, possessor, cardinal or prepositional phrase of the conjunction is left out without a
;;;    warning. With a relative clause SURGE runs out of backtracking.
;;; another way: Join the nouns inside the noun phrase, in the head: "the king and queen of England". In 2.4
;;;    also with a relative clause; or put it in the last member, where the pronoun stands for that one only.

(def-test conjunction-modifiers
  "Ruth and Peter, who opened the letter, are tired."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common)
                      (complex conjunction)
                      (number plural)
                      (distinct ~(((cat proper) (animate yes) (gender feminine) (lex "Ruth"))
                                  ((cat proper) (animate yes) (gender masculine) (lex "Peter"))))
                      (qualifier ((cat clause)
                                  (restrictive no)
                                  (tense past)
                                  (scope {^ partic agent})
                                  (proc ((type material) (lex "open")))
                                  (partic ((agent ((cat common) (animate yes)))
                                           (affected ((cat common) (lex "letter")))))))))
            (attribute ((cat ap) (lex "tired")))))))

(def-test conjunction-modifiers-workaround
  "The king and queen of England are tired."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common)
                      (number plural)
                      (head ((complex conjunction) (distinct ~(((lex "king")) ((lex "queen"))))))
                      (qualifier ((cat pp)
                                  (prep ((lex "of")))
                                  (np ((cat proper) (lex "England")))))))
            (attribute ((cat ap) (lex "tired")))))))


;;; ====================================================================================================
;;; comparative-correlation: "The more Ruth sleeps, the happier she is."
;;; in 2.4: (complex comparative-correlation); the comparative phrase of each member is in front, or scope
;;;    says which (code/correlation.lisp).
;;; before: No way to say it.

(def-test comparative-correlation
  "The more Ruth sleeps, the happier she is."
  ((cat clause)
   (complex comparative-correlation)
   (distinct ~(((cat clause)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth"))))))
               ((cat clause)
                (proc ((type ascriptive)))
                (partic ((carrier ((cat personal-pronoun) (gender feminine) (animate yes)))
                         (attribute ((cat ap) (comparative yes) (lex "happy"))))))))))


;;; ====================================================================================================
;;; exclamations: Exclamations: "What a beautiful garden!", "How tired Ruth is!"
;;; in 2.4: An embedded question on its own with (end-punctuation "!"); "What a beautiful garden!" is in
;;;    such-a.
;;; before: No way to say it.

(def-test exclamations
  "How tired Ruth is!"
  ((cat clause)
   (mood wh-nominal)
   (scope {^ partic attribute})
   (end-punctuation "!")
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat ap) (lex "tired") (interrogative yes)))))))


;;; ====================================================================================================
;;; raising-with-there: "There seems to be a problem."
;;; in 2.4: (raising ((lex "seem"))) on the clause, also for "likely", "is said" and "stopped raining"; the
;;;    tense and polarity of the second verb are in (raising ((complement ...))) (code/raising.lisp).
;;; before: Seem has to be given as a modal.
;;; another way: (epistemic-modality "seems to"), which does not change with the tense or the subject.

(def-test raising-with-there
  "There seemed to be a problem."
  ((cat clause)
   (tense past)
   (raising ((lex "seem")))
   (proc ((type existential)))
   (partic ((located ((cat common) (definite no) (lex "problem")))))))

(def-test raising-with-there-workaround
  "There seems to be a problem."
  ((cat clause)
   (epistemic-modality "seems to")
   (proc ((type existential)))
   (partic ((located ((cat common) (definite no) (lex "problem")))))))
