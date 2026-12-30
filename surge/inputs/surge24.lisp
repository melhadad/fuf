;;; -*- Mode:Lisp; Syntax:Common-Lisp; Package: FUG5 -*-
;;; -----------------------------------------------------------------------
;;; File:         surge24.lisp
;;; Description:  Inputs for what is new in SURGE 2.4
;;; Created:      28 Dec 2026
;;; Package:      FUG5
;;; -----------------------------------------------------------------------

(in-package "FUG5")

;; Most of the new features come from SURGE 2.3 (Charles Callaway, 2005).
;; The code is new; the names of the features are the same where they could be.

;; ============================================================
;; BUGS OF SURGE 2.2
;; ============================================================
;; The FDs were right and the sentences wrong.

(def-test ordinal-word
  "The last two letters."
  ((cat common)
   (lex "letter")
   (number plural)
   (ordinal ((lex "last")))
   (cardinal ((value 2)))))

(def-test singular-team
  "Utah Jazz has won."
  ((cat clause)
   (tense present-perfect)
   (proc ((type material) (lex "win")))
   (partic ((agent ((cat compound-proper)
                    (head ((cat team-name)
                           (home ((lex "Utah")))
                           (franchise ((lex "Jazz")))))))))))

(def-test question-adverb
  "Has Ruth already opened the letter?"
  ((cat clause)
   (mood yes-no)
   (tense present-perfect)
   (adverb ((lex "already")))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test question-adverb-wh
  "What has Ruth already opened?"
  ((cat clause)
   (mood wh)
   (scope {^ partic affected})
   (tense present-perfect)
   (adverb ((lex "already")))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((animate no)))))))

(def-test wh-noun-attribute
  "What did Ruth become?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic attribute})
   (proc ((type ascriptive) (lex "become")))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat common) (definite no) (lex "nurse")))))))

(def-test addressee
  "Peter told Ruth a story."
  ((cat clause)
   (tense past)
   (proc ((type verbal) (lex "tell")))
   (partic ((sayer ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (addressee ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (verbalization ((cat common) (definite no) (lex "story")))))))

(def-test addressee-that
  "Peter told Ruth that the letter is open."
  ((cat clause)
   (tense past)
   (proc ((type verbal) (lex "tell") (object-clause that)))
   (partic ((sayer ((cat proper) (lex "Peter")))
            (addressee ((cat proper) (lex "Ruth")))
            (verbalization ((cat clause)
                            (mood bound-nominal)
                            (proc ((type ascriptive)))
                            (partic ((carrier ((cat common) (lex "letter")))
                                     (attribute ((lex "open")))))))))))

(def-test addressee-to
  "Peter told a story to Ruth."
  ((cat clause)
   (tense past)
   (proc ((type verbal) (lex "tell") (dative-prep "to")))
   (dative-move no)
   (partic ((sayer ((cat proper) (lex "Peter")))
            (addressee ((cat proper) (lex "Ruth")))
            (verbalization ((cat common) (definite no) (lex "story")))))))

(def-test addressee-passive
  "Ruth was told a story by Peter."
  ((cat clause)
   (tense past)
   (proc ((type verbal) (lex "tell") (voice passive)))
   (partic ((sayer ((cat proper) (lex "Peter")))
            (addressee ((cat proper) (lex "Ruth")))
            (verbalization ((cat common) (definite no) (lex "story")))))))

(def-test addressee-question
  "To whom did Peter tell a story?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic addressee})
   (proc ((type verbal) (lex "tell")))
   (partic ((sayer ((cat proper) (lex "Peter")))
            (addressee ((animate yes)))
            (verbalization ((cat common) (definite no) (lex "story")))))))

(def-test addressee-relative
  "The nurse to whom Peter told a story."
  ((cat common)
   (lex "nurse")
   (animate yes)
   (qualifier ((cat clause)
               (mood relative)
               (scope {^ partic addressee})
               (tense past)
               (proc ((type verbal) (lex "tell")))
               (partic ((sayer ((cat proper) (lex "Peter")))
                        (addressee ((animate yes)))
                        (verbalization ((cat common) (definite no) (lex "story")))))))))

(def-test addressee-pp
  "Peter said a word to Ruth."
  ((cat clause)
   (tense past)
   (proc ((type verbal) (lex "say")))
   (partic ((sayer ((cat proper) (lex "Peter")))
            (addressee ((cat pp) (prep ((lex "to"))) (np ((cat proper) (lex "Ruth")))))
            (verbalization ((cat common) (definite no) (lex "word")))))))

(def-test addressee-pp-that
  "Peter said to Ruth that the letter is open."
  ((cat clause)
   (tense past)
   (proc ((type verbal) (lex "say") (object-clause that)))
   (partic ((sayer ((cat proper) (lex "Peter")))
            (addressee ((cat pp) (prep ((lex "to"))) (np ((cat proper) (lex "Ruth")))))
            (verbalization ((cat clause)
                            (mood bound-nominal)
                            (proc ((type ascriptive)))
                            (partic ((carrier ((cat common) (lex "letter")))
                                     (attribute ((lex "open")))))))))))

(def-test addressee-pp-passive
  "A word was said to Ruth by Peter."
  ((cat clause)
   (tense past)
   (proc ((type verbal) (lex "say") (voice passive)))
   (partic ((sayer ((cat proper) (lex "Peter")))
            (addressee ((cat pp) (prep ((lex "to"))) (np ((cat proper) (lex "Ruth")))))
            (verbalization ((cat common) (definite no) (lex "word")))))))

(def-test addressee-pp-what
  "What did Peter say to Ruth?"
  ((cat clause)
   (mood wh)
   (scope {^ partic verbalization})
   (tense past)
   (proc ((type verbal) (lex "say")))
   (partic ((sayer ((cat proper) (lex "Peter")))
            (addressee ((cat pp) (prep ((lex "to"))) (np ((cat proper) (lex "Ruth")))))
            (verbalization ((animate no)))))))

(def-test addressee-pp-question
  "To whom did Peter say a word?"
  ((cat clause)
   (mood wh)
   (scope {^ partic addressee})
   (tense past)
   (proc ((type verbal) (lex "say")))
   (partic ((sayer ((cat proper) (lex "Peter")))
            (addressee ((cat pp) (prep ((lex "to")))))
            (verbalization ((cat common) (definite no) (lex "word")))))))

(def-test addressee-pp-that-question
  "Who said to Ruth that the letter is open?"
  ((cat clause)
   (mood wh)
   (scope {^ partic sayer})
   (tense past)
   (proc ((type verbal) (lex "say") (object-clause that)))
   (partic ((sayer ((animate yes)))
            (addressee ((cat pp) (prep ((lex "to"))) (np ((cat proper) (lex "Ruth")))))
            (verbalization ((cat clause)
                            (mood bound-nominal)
                            (proc ((type ascriptive)))
                            (partic ((carrier ((cat common) (lex "letter")))
                                     (attribute ((lex "open")))))))))))

(def-test addressee-pp-only
  "To whom did Peter speak?"
  ((cat clause)
   (mood wh)
   (scope {^ partic addressee})
   (tense past)
   (proc ((type verbal) (lex "speak")))
   (partic ((sayer ((cat proper) (lex "Peter")))
            (addressee ((cat pp) (prep ((lex "to")))))))))

(def-test partitive-number
  "Two of the nurses are tired."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat partitive)
                      (part ((value 2) (digit no)))
                      (part-of ((cat common) (number plural) (lex "nurse")))))
            (attribute ((cat ap) (lex "tired")))))))

(def-test measure-number
  "20 points were scored by Peter."
  ((cat clause)
   (tense past)
   (proc ((type material) (effect-type creative) (voice passive) (lex "score")))
   (partic ((agent ((cat proper) (animate yes) (lex "Peter")))
            (created ((cat measure) (quantity ((value 20))) (unit ((lex "point")))))))))

(def-test adverb-with-be
  "Ruth is always tired."
  ((cat clause)
   (adverb ((lex "always")))
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat ap) (lex "tired")))))))

(def-test a-an
  "An American nurse."
  ((cat common) (definite no) (lex "nurse") (describer ((lex "American")))))

(def-test a-an-hour
  "An hour."
  ((cat common) (definite no) (lex "hour")))

(def-test a-an-university
  "A university."
  ((cat common) (definite no) (lex "university")))

(def-test a-an-quote
  "An ``honest'' letter."
  ((cat common)
   (definite no)
   (lex "letter")
   (describer ((lex "honest") (punctuation ((before "``") (after "''")))))))

(def-test another
  "Another letter."
  ((cat common) (definite no) (status "other") (lex "letter")))

(def-test for-who
  "For whom did Ruth open the letter?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ circum behalf})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test participle-pronoun-subject
  "Her opening the letter surprised Peter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "surprise") (subject-clause present-participle)))
   (partic ((agent ((cat clause)
                    (mood present-participle)
                    (proc ((type material) (lex "open")))
                    (partic ((agent ((cat personal-pronoun)
                                     (gender feminine)
                                     (animate yes)))
                             (affected ((cat common) (lex "letter")))))))
            (affected ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))))

(def-test apposition-comma
  "Ruth, my sister, opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common)
                    (complex apposition)
                    (restrictive no)
                    (distinct ~(((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))
                                ((cat common)
                                 (lex "sister")
                                 (possessor ((cat personal-pronoun) (person first))))))))
            (affected ((cat common) (lex "letter")))))))

(def-test reflexive-gender
  "Peter hurt himself."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "hurt")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat personal-pronoun) (case reflexive) (gender masculine)))))))

(def-test multiplier-one
  ("Twice the price."
   "Double the price.")
  ((cat common) (lex "price") (multiplier ((value 2)))))

(def-test spelling-quizzes
  "The quizzes."
  ((cat common) (number plural) (lex "quiz")))

(def-test spelling-stomachs
  "The stomachs."
  ((cat common) (number plural) (lex "stomach")))

(def-test spelling-worse
  "Ruth is worse."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat ap) (lex "bad") (comparative yes)))))))

(def-test possessor-with-qualifier
  "The king of England's car."
  ((cat common)
   (lex "car")
   (possessor ((cat common)
               (lex "king")
               (qualifier ((cat pp)
                           (prep ((lex "of")))
                           (np ((cat proper) (lex "England")))))))))

(def-test possessor-with-qualifier-s
  "The king of the Netherlands' car."
  ((cat common)
   (lex "car")
   (possessor ((cat common)
               (lex "king")
               (qualifier ((cat pp)
                           (prep ((lex "of")))
                           (np ((cat common) (lex "Netherlands")))))))))

;; ============================================================
;; CONTRACTIONS
;; ============================================================
;; Verbs are contracted: (gr) sets *formality* to informal.  (formality formal) in a constituent,
;; or in one around it, gives the full forms.  (formality informal) inside it contracts again.
;; *contractions* in src/lexicon.lisp, CONTRACT in src/linearize3.lisp.

(def-test informal-not
  "Ruth didn't open the letter."
  ((cat clause)
   (tense past)
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (lex "Ruth")))
            (affected ((cat common) (lex "letter") (definite yes)))))))

(def-test informal-not-question
  "Didn't Ruth open the letter?"
  ((cat clause)
   (mood yes-no)
   (tense past)
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (lex "Ruth")))
            (affected ((cat common) (lex "letter") (definite yes)))))))

(def-test informal-is
  "She's tired."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat personal-pronoun) (gender feminine)))
            (attribute ((cat ap) (lex "tired")))))))

(def-test informal-is-not
  "She isn't tired."
  ((cat clause)
   (polarity negative)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat personal-pronoun) (gender feminine)))
            (attribute ((cat ap) (lex "tired")))))))

(def-test informal-am-not
  "I'm not tired."
  ((cat clause)
   (polarity negative)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat personal-pronoun) (person first)))
            (attribute ((cat ap) (lex "tired")))))))

(def-test informal-am-not-question
  "Aren't I right?"
  ((cat clause)
   (mood yes-no)
   (polarity negative)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat personal-pronoun) (person first)))
            (attribute ((cat ap) (lex "right")))))))

(def-test informal-main-have
  "She has a letter."
  ((cat clause)
   (proc ((type possessive)))
   (partic ((possessor ((cat personal-pronoun) (gender feminine)))
            (possessed ((cat common) (lex "letter") (definite no)))))))

(def-test informal-has
  "She's opened the letter."
  ((cat clause)
   (tense present-perfect)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (gender feminine)))
            (affected ((cat common) (lex "letter") (definite yes)))))))

(def-test informal-who-has
  "Who's opened the letter?"
  ((cat clause)
   (mood wh)
   (scope {^ partic agent})
   (tense present-perfect)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (animate yes)))
            (affected ((cat common) (lex "letter") (definite yes)))))))

(def-test informal-what-has
  "What has she opened?"
  ((cat clause)
   (mood wh)
   (scope {^ partic affected})
   (tense present-perfect)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (gender feminine)))
            (affected ((cat common) (lex "letter") (definite yes)))))))

(def-test informal-is-last
  "What is she?"
  ((cat clause)
   (mood wh)
   (scope {^ partic attribute})
   (proc ((type ascriptive)))
   (partic ((carrier ((cat personal-pronoun) (gender feminine)))
            (attribute ((cat common) (lex "queen")))))))

(def-test informal-what-is
  "What's the problem?"
  ((cat clause)
   (mood wh)
   (scope {^ partic attribute})
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common) (lex "problem")))
            (attribute ((cat common) (lex "delay")))))))

(def-test informal-is-first
  "Is she tired?"
  ((cat clause)
   (mood yes-no)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat personal-pronoun) (gender feminine)))
            (attribute ((cat ap) (lex "tired")))))))

(def-test informal-will
  "She'll open the letter."
  ((cat clause)
   (tense future)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (gender feminine)))
            (affected ((cat common) (lex "letter") (definite yes)))))))

(def-test informal-will-not
  "She won't open the letter."
  ((cat clause)
   (tense future)
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (gender feminine)))
            (affected ((cat common) (lex "letter") (definite yes)))))))

(def-test informal-had
  "She'd opened the letter."
  ((cat clause)
   (tense past-perfect)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (gender feminine)))
            (affected ((cat common) (lex "letter") (definite yes)))))))

(def-test informal-had-not
  "She hadn't opened the letter."
  ((cat clause)
   (tense past-perfect)
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (gender feminine)))
            (affected ((cat common) (lex "letter") (definite yes)))))))

(def-test informal-relative
  "The man who opened it is tired."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common)
                      (animate yes)
                      (lex "man")
                      (qualifier ((cat clause)
                                  (mood relative)
                                  (scope {^ partic agent})
                                  (tense past)
                                  (proc ((type material) (lex "open")))
                                  (partic ((affected ((cat personal-pronoun)
                                                      (gender neuter)))))))))
            (attribute ((cat ap) (lex "tired")))))))

(def-test informal-relative-is
  "The man who's tired is old."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common)
                      (lex "man")
                      (animate yes)
                      (qualifier ((cat clause)
                                  (mood relative)
                                  (scope {^ partic carrier})
                                  (proc ((type ascriptive)))
                                  (partic ((attribute ((cat ap) (lex "tired")))))))))
            (attribute ((cat ap) (lex "old")))))))

(def-test informal-there
  "There's a letter."
  ((cat clause)
   (proc ((type existential)))
   (partic ((located ((cat common) (lex "letter") (definite no)))))))

(def-test informal-embedded
  "I know what it is."
  ((cat clause)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat personal-pronoun) (person first)))
            (phenomenon ((cat clause)
                         (mood bound-nominal)
                         (binder ((lex "what")))
                         (controlled {^ partic attribute})
                         (proc ((type ascriptive)))
                         (partic ((carrier ((cat personal-pronoun) (gender neuter)))
                                  (attribute ((cat common) (lex "letter")))))))))))

(def-test informal-embedded-adverb
  "I know what it is now."
  ((cat clause)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat personal-pronoun) (person first)))
            (phenomenon ((cat clause)
                         (mood bound-nominal)
                         (binder ((lex "what")))
                         (controlled {^ partic attribute})
                         (proc ((type ascriptive)))
                         (partic ((carrier ((cat personal-pronoun) (gender neuter)))
                                  (attribute ((cat common) (lex "letter")))))
                         (circum ((time ((cat adv) (lex "now")))))))))))

(def-test informal-imperative
  "Don't open the letter."
  ((cat clause)
   (mood imperative)
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((affected ((cat common) (lex "letter") (definite yes)))))))

(def-test informal-where-now
  "Where is it now?"
  ((cat clause)
   (mood wh)
   (scope {^ partic location})
   (proc ((type locative)))
   (partic ((located ((cat personal-pronoun) (gender neuter)))
            (location ((cat adv) (lex "here")))))
   (circum ((time ((cat adv) (lex "now")))))))

(def-test informal-that
  "That's it."
  ((cat clause)
   (proc ((type ascriptive) (mode equative)))
   (partic ((identified ((cat demonstrative-pronoun) (distance far)))
            (identifier ((cat personal-pronoun) (gender neuter)))))))

(def-test informal-let-us
  "Let us in."
  ((cat clause)
   (mood imperative)
   (proc ((type material) (lex "let")))
   (partic ((affected ((cat personal-pronoun) (person first) (number plural)))))
   (pred-modif ((direction ((cat adv) (lex "in")))))))

(def-test informal-cannot
  "Ruth can't open the letter."
  ((cat clause)
   (deontic-modality "can")
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test informal-cannot-question
  "Can't Ruth open the letter?"
  ((cat clause)
   (mood yes-no)
   (deontic-modality "can")
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test informal-must-not
  "Ruth must not open the letter."
  ((cat clause)
   (deontic-modality "must")
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test formal-not
  "Ruth did not open the letter."
  ((cat clause)
   (formality formal)
   (tense past)
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test formal-not-question
  "Did not Ruth open the letter?"
  ((cat clause)
   (formality formal)
   (mood yes-no)
   (tense past)
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test formal-is
  "She is tired."
  ((cat clause)
   (formality formal)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat personal-pronoun) (gender feminine)))
            (attribute ((cat ap) (lex "tired")))))))

(def-test formal-cannot
  "Ruth cannot open the letter."
  ((cat clause)
   (formality formal)
   (deontic-modality "can")
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test formal-cannot-question
  "Cannot Ruth open the letter?"
  ((cat clause)
   (formality formal)
   (mood yes-no)
   (deontic-modality "can")
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test formal-part
  "I don't know that she is not tired."
  ((cat clause)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat personal-pronoun) (person first)))
            (phenomenon ((cat clause)
                         (formality formal)
                         (mood bound)
                         (polarity negative)
                         (proc ((type ascriptive)))
                         (partic ((carrier ((cat personal-pronoun) (gender feminine)))
                                  (attribute ((cat ap) (lex "tired")))))))))
   (polarity negative)))

(def-test formal-part-informal
  "I do not know that she isn't tired."
  ((cat clause)
   (formality formal)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat personal-pronoun) (person first)))
            (phenomenon ((cat clause)
                         (formality informal)
                         (mood bound)
                         (polarity negative)
                         (proc ((type ascriptive)))
                         (partic ((carrier ((cat personal-pronoun) (gender feminine)))
                                  (attribute ((cat ap) (lex "tired")))))))))
   (polarity negative)))

(def-test formal-quoted
  "Peter said, ``She is tired.''"
  ((cat clause)
   (tense past)
   (proc ((type verbal) (lex "say")))
   (partic ((sayer ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (verbalization ((cat clause)
                            (quoted yes)
                            (formality formal)
                            (proc ((type ascriptive)))
                            (partic ((carrier ((cat personal-pronoun) (gender feminine)))
                                     (attribute ((cat ap) (lex "tired")))))))))))

;; ============================================================
;; PUNCTUATION, CAPITALS AND NUMBERS
;; ============================================================
;; (end-punctuation X) at the top of the FD: "!", "...", none.
;; (capitalize X) at the top of the FD, or under punctuation for one constituent:
;; title, every-word, all-words, no.
;; (punctuation ((before X) (after X))): quotes and brackets. A comma or a period goes
;; before a closing quote and after a closing bracket.
;; (punctuation ((append-before X) (append-after X))): signs written next to the word.
;; Of a cardinal: (percent yes), (prefix "$"), (number-units "million"), (format comma).

(def-test mark-exclamation
  "Ruth opened the letter!"
  ((cat clause)
   (end-punctuation "!")
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (lex "Ruth")))
            (affected ((cat common) (lex "letter") (definite yes)))))))

(def-test capitals-title
  "The Queen Opened an Honest Letter from the King"
  ((cat clause)
   (end-punctuation none)
   (capitalize title)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common) (lex "queen")))
            (affected ((cat common)
                       (lex "letter")
                       (definite no)
                       (describer ((lex "honest")))
                       (qualifier ((cat pp)
                                   (prep ((lex "from")))
                                   (np ((cat common) (lex "king")))))))))))

(def-test capitals-every-word
  "The Queen Opened An Honest Letter From The King"
  ((cat clause)
   (end-punctuation none)
   (capitalize every-word)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common) (lex "queen")))
            (affected ((cat common)
                       (lex "letter")
                       (definite no)
                       (describer ((lex "honest")))
                       (qualifier ((cat pp)
                                   (prep ((lex "from")))
                                   (np ((cat common) (lex "king")))))))))))

(def-test capitals-all-words
  "THE QUEEN OPENED AN HONEST LETTER FROM THE KING"
  ((cat clause)
   (end-punctuation none)
   (capitalize all-words)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common) (lex "queen")))
            (affected ((cat common)
                       (lex "letter")
                       (definite no)
                       (describer ((lex "honest")))
                       (qualifier ((cat pp)
                                   (prep ((lex "from")))
                                   (np ((cat common) (lex "king")))))))))))

(def-test capitals-no
  "the queen opened a letter."
  ((cat clause)
   (capitalize no)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common) (lex "queen")))
            (affected ((cat common) (lex "letter") (definite no)))))))

(def-test capitals-part-not
  "Peter knows That She Isn't Tired."
  ((cat clause)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood bound)
                         (punctuation ((capitalize title)))
                         (polarity negative)
                         (proc ((type ascriptive)))
                         (partic ((carrier ((cat personal-pronoun) (gender feminine)))
                                  (attribute ((cat ap) (lex "tired")))))))))))

(def-test capitals-inside
  "iPhone."
  ((cat proper) (lex "iPhone")))

(def-test quotes-end
  "Ruth read ``The House of Cards.''"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (lex "Ruth")))
            (affected ((cat common)
                       (lex "house")
                       (definite yes)
                       (qualifier ((cat pp)
                                   (prep ((lex "of")))
                                   (np ((cat common)
                                        (lex "card")
                                        (number plural)
                                        (definite no)))))
                       (punctuation ((before "``") (after "''") (capitalize title)))))))))

(def-test quotes-middle
  "Ruth read \"The House of Cards\" yesterday."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (lex "Ruth")))
            (affected ((cat common)
                       (lex "house")
                       (definite yes)
                       (qualifier ((cat pp)
                                   (prep ((lex "of")))
                                   (np ((cat common)
                                        (lex "card")
                                        (number plural)
                                        (definite no)))))
                       (punctuation ((before "\"") (after "\"") (capitalize title)))))))
   (circum ((time ((cat adv) (lex "yesterday")))))))

(def-test quotes-question
  "Did Ruth read \"the house\"?"
  ((cat clause)
   (mood yes-no)
   (tense past)
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (lex "Ruth")))
            (affected ((cat common)
                       (lex "house")
                       (definite yes)
                       (punctuation ((before "\"") (after "\"")))))))))

(def-test brackets
  "Ruth read (the house) yesterday."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "read")))
   (partic ((agent ((cat proper) (lex "Ruth")))
            (affected ((cat common)
                       (lex "house")
                       (definite yes)
                       (punctuation ((before "(") (after ")")))))))
   (circum ((time ((cat adv) (lex "yesterday")))))))

(def-test number-percent
  "23% of the letters are open."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat partitive)
                      (part ((cat cardinal) (value 23) (percent yes)))
                      (part-of ((cat common) (lex "letter") (number plural)))))
            (attribute ((lex "open")))))))

(def-test number-percent-word
  "Five percent of the letters."
  ((cat partitive)
   (part ((cat cardinal) (value 5) (percent yes) (digit no)))
   (part-of ((cat common) (lex "letter") (number plural)))))

(def-test number-comma
  "12,000 letters."
  ((cat common) (lex "letter") (definite no) (cardinal ((value 12000) (format comma)))))

(def-test number-million
  "Five million letters."
  ((cat common)
   (lex "letter")
   (definite no)
   (cardinal ((value 5) (number-units "million")))))

(def-test number-million-digits
  "2.5 million letters."
  ((cat common)
   (lex "letter")
   (definite no)
   (cardinal ((value 2.5) (number-units "million")))))

(def-test number-dollars
  "An $8 letter."
  ((cat common)
   (lex "letter")
   (definite no)
   (number singular)
   (classifier ((cat cardinal) (value 8) (prefix "$")))))

(def-test number-append-before
  "An $80 letter."
  ((cat common)
   (lex "letter")
   (definite no)
   (number singular)
   (classifier ((lex "80") (punctuation ((append-before "$")))))))

(def-test number-append-after
  "An 80F letter."
  ((cat common)
   (lex "letter")
   (definite no)
   (number singular)
   (classifier ((lex "80") (punctuation ((append-after "F")))))))

;; ============================================================
;; CLAUSES
;; ============================================================
;; At the front: interjection, response, and addressee, which can also be at the end
;; with (position end).
;; Adverbs: pre-adverb, adverb, internal-adverb, post-adverb, from the subject to the end
;; of the verb group.
;; Of the process: (particle-position front), (reflexive yes).
;; (verb-fronted yes): the verb before the subject.
;; A clause can be a carrier, an attribute, an identified and an identifier.

(def-test response
  "Yes, Ruth opened the letter."
  ((cat clause)
   (tense past)
   (response ((lex "yes")))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (lex "Ruth"))) (affected ((cat common) (lex "letter")))))))

(def-test interjection
  "Oh, Ruth opened the letter."
  ((cat clause)
   (tense past)
   (interjection ((lex "oh")))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (lex "Ruth"))) (affected ((cat common) (lex "letter")))))))

(def-test interjection-emphatic
  "Oh! The queen opened the letter."
  ((cat clause)
   (tense past)
   (interjection ((lex "oh") (emphatic yes)))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common) (lex "queen"))) (affected ((cat common) (lex "letter")))))))

(def-test address
  "Ruth, open the letter."
  ((cat clause)
   (mood imperative)
   (addressee ((cat proper) (lex "Ruth")))
   (proc ((type material) (lex "open")))
   (partic ((affected ((cat common) (lex "letter")))))))

(def-test address-end
  "Open the letter, Ruth."
  ((cat clause)
   (mood imperative)
   (addressee ((cat proper) (lex "Ruth") (position end)))
   (proc ((type material) (lex "open")))
   (partic ((affected ((cat common) (lex "letter")))))))

(def-test address-question
  "Oh, yes, Peter, did Ruth open the letter yesterday?"
  ((cat clause)
   (mood yes-no)
   (tense past)
   (interjection ((lex "oh")))
   (response ((lex "yes")))
   (addressee ((cat proper) (lex "Peter")))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (lex "Ruth"))) (affected ((cat common) (lex "letter")))))
   (circum ((time ((cat adv) (lex "yesterday")))))))

(def-test address-end-adverbials
  "In order to read it, Ruth opened the letter yesterday, Peter."
  ((cat clause)
   (tense past)
   (addressee ((cat proper) (lex "Peter") (position end)))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (lex "Ruth"))) (affected ((cat common) (lex "letter")))))
   (circum ((time ((cat adv) (lex "yesterday")))
            (purpose ((cat clause)
                      (mood infinitive)
                      (proc ((type material) (lex "read")))
                      (partic ((affected ((cat personal-pronoun) (gender neuter)))))))))))

(def-test particle-end
  "Ruth picked the letter up."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "pick") (particle "up")))
   (partic ((agent ((cat proper) (lex "Ruth"))) (affected ((cat common) (lex "letter")))))))

(def-test particle-front
  "Ruth picked up the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "pick") (particle "up") (particle-position front)))
   (partic ((agent ((cat proper) (lex "Ruth"))) (affected ((cat common) (lex "letter")))))))

(def-test particle-front-pronoun
  "Ruth picked it up."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "pick") (particle "up") (particle-position front)))
   (partic ((agent ((cat proper) (lex "Ruth")))
            (affected ((cat personal-pronoun) (gender neuter)))))))

(def-test particle-no-object
  "The plane took off yesterday."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "take") (particle "off")))
   (partic ((agent ((cat common) (lex "plane")))))
   (circum ((time ((cat adv) (lex "yesterday")))))))

(def-test particle-passive
  "The letter was picked up by Ruth."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "pick") (particle "up") (voice passive)))
   (partic ((agent ((cat proper) (lex "Ruth"))) (affected ((cat common) (lex "letter")))))))

(def-test particle-question
  "What did Ruth pick up?"
  ((cat clause)
   (mood wh)
   (scope {^ partic affected})
   (tense past)
   (proc ((type material) (lex "pick") (particle "up")))
   (partic ((agent ((cat proper) (lex "Ruth"))) (affected ((cat common) (lex "letter")))))))

(def-test adverb-before
  "Ruth probably has opened the letter."
  ((cat clause)
   (tense present-perfect)
   (pre-adverb ((lex "probably")))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (lex "Ruth"))) (affected ((cat common) (lex "letter")))))))

(def-test adverb-three
  "Ruth probably has already carefully opened the letter."
  ((cat clause)
   (tense present-perfect)
   (pre-adverb ((lex "probably")))
   (adverb ((lex "already")))
   (internal-adverb ((lex "carefully")))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (lex "Ruth"))) (affected ((cat common) (lex "letter")))))))

(def-test adverb-inside-passive
  "The letter has been carefully opened."
  ((cat clause)
   (tense present-perfect)
   (internal-adverb ((lex "carefully")))
   (proc ((type material) (lex "open") (voice passive)))
   (partic ((affected ((cat common) (lex "letter")))))))

(def-test adverb-inside
  "Ruth never carefully opened the letter."
  ((cat clause)
   (tense past)
   (adverb ((lex "never")))
   (internal-adverb ((lex "carefully")))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (lex "Ruth"))) (affected ((cat common) (lex "letter")))))))

(def-test adverb-after
  "Ruth looked carefully at the letter."
  ((cat clause)
   (tense past)
   (post-adverb ((lex "carefully")))
   (proc ((type lexical)
             (lex "look")
             (subcat ((1 {^3 lex-roles agent}) (2 {^3 lex-roles target})))))
   (lex-roles ((agent ((cat proper) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter")))))))))

(def-test adverb-pp
  "Ruth had in the end opened the letter."
  ((cat clause)
   (tense past-perfect)
   (adverb ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "end")))))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (lex "Ruth"))) (affected ((cat common) (lex "letter")))))))

(def-test verb-first
  "Said Ruth."
  ((cat clause)
   (tense past)
   (verb-fronted yes)
   (proc ((type verbal) (lex "say")))
   (partic ((sayer ((cat proper) (lex "Ruth")))))))

(def-test reflexive-verb
  "Ruth hurt herself."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "hurt") (reflexive yes)))
   (partic ((agent ((cat proper) (gender feminine) (animate yes) (lex "Ruth")))))))

(def-test reflexive-verb-plural
  "We hurt ourselves."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "hurt") (reflexive yes)))
   (partic ((agent ((cat personal-pronoun) (person first) (number plural)))))))

(def-test reflexive-verb-second
  "You like yourself."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "like") (reflexive yes)))
   (partic ((processor ((cat personal-pronoun) (person second)))))))

(def-test reflexive-verb-composite
  "Ruth made herself happy."
  ((cat clause)
   (tense past)
   (proc ((type composite) (relation-type ascriptive) (reflexive yes)))
   (partic ((agent ((cat proper) (gender feminine) (animate yes) (lex "Ruth")))
            (affected ((cat personal-pronoun)))
            (attribute ((cat ap) (lex "happy")))))))

(def-test clause-as-attribute
  "The plan is to open the letter."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common) (lex "plan")))
            (attribute ((cat clause)
                        (mood to-infinitive)
                        (proc ((type material) (lex "open")))
                        (partic ((affected ((cat common) (lex "letter")))))))))))

(def-test clause-as-identifier
  "The plan is to open the letter."
  ((cat clause)
   (proc ((type ascriptive) (mode equative)))
   (partic ((identified ((cat common) (lex "plan")))
            (identifier ((cat clause)
                         (mood to-infinitive)
                         (proc ((type material) (lex "open")))
                         (partic ((affected ((cat common) (lex "letter")))))))))))

(def-test clause-as-identifier-that
  "The problem is that the letter is open."
  ((cat clause)
   (proc ((type ascriptive) (mode equative)))
   (partic ((identified ((cat common) (lex "problem")))
            (identifier ((cat clause)
                         (mood bound-nominal)
                         (proc ((type ascriptive)))
                         (partic ((carrier ((cat common) (lex "letter")))
                                  (attribute ((cat ap) (lex "open")))))))))))

(def-test clause-as-carrier
  "That the letter is open is obvious."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat clause)
                      (mood bound-nominal)
                      (proc ((type ascriptive)))
                      (partic ((carrier ((cat common) (lex "letter")))
                               (attribute ((cat ap) (lex "open")))))))
            (attribute ((cat ap) (lex "obvious")))))))

(def-test clause-as-carrier-participle
  "Opening the letter was a mistake."
  ((cat clause)
   (tense past)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat clause)
                      (mood present-participle)
                      (proc ((type material) (lex "open")))
                      (partic ((affected ((cat common) (lex "letter")))))))
            (attribute ((cat common) (definite no) (lex "mistake")))))))

(def-test clause-as-attribute-made
  "Ruth made Peter open the letter."
  ((cat clause)
   (tense past)
   (proc ((type composite) (relation-type ascriptive)))
   (partic ((agent ((cat proper) (lex "Ruth")))
            (affected ((cat proper) (lex "Peter")))
            (attribute ((cat clause)
                        (proc ((type material) (lex "open")))
                        (controlled {^ partic agent})
                        (partic ((agent ((cat proper) (lex "Peter")))
                                 (affected ((cat common) (lex "letter")))))))))))

;; ============================================================
;; MODALS AND NEGATION
;; ============================================================
;; The modals with every tense: modality in code/verb-group.lisp.  In the past they take have.
;; Not before an infinitive or a participle, without do: verb-polarity in code/verb-group.lisp.

(def-test modal-progressive
  "Ruth must be sleeping."
  ((cat clause)
   (tense present-progressive)
   (epistemic-modality inference)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test modal-past
  "Ruth could have opened the letter."
  ((cat clause)
   (tense past)
   (epistemic-modality possible)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-past-must
  "Ruth must have slept."
  ((cat clause)
   (tense past)
   (epistemic-modality inference)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test modal-past-progressive
  "Ruth must have been sleeping."
  ((cat clause)
   (tense past-progressive)
   (epistemic-modality inference)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test modal-perfect
  "Ruth should have slept."
  ((cat clause)
   (tense present-perfect)
   (epistemic-modality "should")
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test modal-past-passive
  "The letter must have been opened by Ruth."
  ((cat clause)
   (tense past)
   (deontic-modality duty)
   (proc ((type material) (voice passive) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-past-question
  "Could Ruth have slept?"
  ((cat clause)
   (tense past)
   (mood yes-no)
   (epistemic-modality possible)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test modal-past-negative
  "Ruth may not have slept."
  ((cat clause)
   (tense past)
   (polarity negative)
   (epistemic-modality "may")
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test modal-future
  "Ruth will sleep."
  ((cat clause)
   (tense future)
   (epistemic-modality inference)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test modal-fact
  "Ruth sleeps."
  ((cat clause)
   (epistemic-modality fact)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test negative-non-finite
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

(def-test negative-non-finite-imperative
  "Don't be sad."
  ((cat clause)
   (mood imperative)
   (polarity negative)
   (proc ((type ascriptive)))
   (partic ((attribute ((cat ap) (lex "sad")))))))

(def-test negative-infinitive-adverb
  "Ruth tried not always to open the letter."
  ((cat clause)
   (tense past)
   (proc ((type mental) (lex "try")))
   (partic ((processor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (phenomenon ((cat clause)
                         (mood to-infinitive)
                         (controlled {^ partic agent})
                         (polarity negative)
                         (adverb ((lex "always")))
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((index {^4 processor index})))
                                  (affected ((cat common) (lex "letter")))))))))))

(def-test negative-infinitive-perfect
  "Ruth tried not to have opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type mental) (lex "try")))
   (partic ((processor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (phenomenon ((cat clause)
                         (mood to-infinitive)
                         (controlled {^ partic agent})
                         (polarity negative)
                         (tense present-perfect)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((index {^4 processor index})))
                                  (affected ((cat common) (lex "letter")))))))))))

(def-test negative-infinitive-passive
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
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender masculine)
                                          (lex "Peter")))
                                  (affected ((index {^4 processor index})))))))))))

(def-test negative-participle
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

(def-test negative-qualifier
  "The letters not opened by Ruth."
  ((cat common)
   (number plural)
   (lex "letter")
   (qualifier ((cat clause)
               (mood past-participle)
               (polarity negative)
               (controlled {^ partic affected})
               (proc ((type material) (lex "open")))
               (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
                        (affected ((index {^4 index})))))))))

(def-test negative-subjunctive
  "Peter demanded that Ruth not open the letter."
  ((cat clause)
   (tense past)
   (proc ((type mental) (lex "demand") (object-clause that)))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood bound-nominal-subjunctive)
                         (polarity negative)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (lex "letter")))))))))))

(def-test negative-imperative-adverb
  "Don't always open the letter."
  ((cat clause)
   (mood imperative)
   (polarity negative)
   (adverb ((lex "always")))
   (proc ((type material) (lex "open")))
   (partic ((affected ((cat common) (lex "letter")))))))

;; ============================================================
;; EMBEDDED QUESTIONS
;; ============================================================
;; (mood wh-nominal) and (mood wh-ever-nominal), with a scope as in (mood wh): code/mood.lisp.
;; (interrogative yes) on an adjective or an adverb: how tired, how quickly.
;; The binder of a clause can be of any category.

(def-test wh-nominal-attribute
  "I know what love is."
  ((cat clause)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat personal-pronoun) (person first)))
            (phenomenon ((cat clause)
                         (mood wh-nominal)
                         (scope {^ partic attribute})
                         (proc ((type ascriptive)))
                         (partic ((carrier ((cat common) (lex "love") (countable no)))
                                  (attribute ((cat common) (lex "feeling")))))))))))

(def-test wh-nominal-subject
  "I know who opened the letter."
  ((cat clause)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat personal-pronoun) (person first)))
            (phenomenon ((cat clause)
                         (mood wh-nominal)
                         (scope {^ partic agent})
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((animate yes)))
                                  (affected ((cat common) (lex "letter")))))))))))

(def-test wh-nominal-object
  "I know what Ruth opened."
  ((cat clause)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat personal-pronoun) (person first)))
            (phenomenon ((cat clause)
                         (mood wh-nominal)
                         (scope {^ partic affected})
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper) (lex "Ruth")))
                                  (affected ((cat common) (lex "letter") (animate no)))))))))))

(def-test wh-nominal-as-carrier
  "What they did next was surprising."
  ((cat clause)
   (tense past)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat clause)
                      (mood wh-nominal)
                      (tense past)
                      (scope {^ partic affected})
                      (proc ((type material) (lex "do")))
                      (partic ((agent ((cat personal-pronoun) (number plural)))
                               (affected ((animate no)))))
                      (circum ((time ((cat adv) (lex "next")))))))
            (attribute ((cat ap) (lex "surprising")))))))

(def-test wh-nominal-as-attribute
  "The question is who opened the letter."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common) (lex "question")))
            (attribute ((cat clause)
                        (mood wh-nominal)
                        (scope {^ partic agent})
                        (tense past)
                        (proc ((type material) (lex "open")))
                        (partic ((agent ((animate yes)))
                                 (affected ((cat common) (lex "letter")))))))))))

(def-test wh-ever-nominal-subject
  "Peter helps whoever sleeps."
  ((cat clause)
   (proc ((type mental) (lex "help")))
   (partic ((processor ((cat proper) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood wh-ever-nominal)
                         (scope {^ partic agent})
                         (proc ((type material) (effective no) (lex "sleep")))
                         (partic ((agent ((animate yes)))))))))))

(def-test wh-nominal-where
  "I know where Ruth sleeps."
  ((cat clause)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat personal-pronoun) (person first)))
            (phenomenon ((cat clause)
                         (mood wh-nominal)
                         (scope {^ circum location})
                         (proc ((type material) (effective no) (lex "sleep")))
                         (partic ((agent ((cat proper) (lex "Ruth")))))
                         (circum ((location ((cat pp)
                                             (prep ((lex "in")))
                                             (np ((cat common) (lex "garden")))))))))))))

(def-test wh-nominal-where-is
  "I know where Ruth usually is."
  ((cat clause)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat personal-pronoun) (person first)))
            (phenomenon ((cat clause)
                         (mood wh-nominal)
                         (scope {^ partic location})
                         (adverb ((lex "usually")))
                         (proc ((type locative)))
                         (partic ((located ((cat proper) (lex "Ruth")))
                                  (location ((cat pp)
                                             (prep ((lex "in")))
                                             (np ((cat common) (lex "garden")))))))))))))

(def-test wh-nominal-long-distance
  "I know who you think opened the letter."
  ((cat clause)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat personal-pronoun) (person first)))
            (phenomenon ((cat clause)
                         (mood wh-nominal)
                         (scope {^ partic phenomenon partic agent})
                         (proc ((type mental) (lex "think")))
                         (partic ((processor ((cat personal-pronoun) (person second)))
                                  (phenomenon ((cat clause)
                                               (mood bound-nominal)
                                               (tense past)
                                               (proc ((type material) (lex "open")))
                                               (partic ((agent ((animate yes)))
                                                        (affected ((cat common)
                                                                   (lex "letter")))))))))))))))

(def-test how-adjective
  "How tired is Ruth?"
  ((cat clause)
   (mood wh)
   (scope {^ partic attribute})
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (lex "Ruth")))
            (attribute ((cat ap) (lex "tired") (interrogative yes)))))))

(def-test how-adjective-embedded
  "I know how tired Ruth is."
  ((cat clause)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat personal-pronoun) (person first)))
            (phenomenon ((cat clause)
                         (mood wh-nominal)
                         (scope {^ partic attribute})
                         (proc ((type ascriptive)))
                         (partic ((carrier ((cat proper) (lex "Ruth")))
                                  (attribute ((cat ap) (lex "tired") (interrogative yes)))))))))))

(def-test how-adjective-exclamation
  "How tired Ruth is!"
  ((cat clause)
   (mood wh-nominal)
   (end-punctuation "!")
   (scope {^ partic attribute})
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (lex "Ruth")))
            (attribute ((cat ap) (lex "tired") (interrogative yes)))))))

(def-test how-adverb
  "How quickly did Ruth open the letter?"
  ((cat clause)
   (mood wh)
   (scope {^ circum manner})
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (lex "Ruth"))) (affected ((cat common) (lex "letter")))))
   (circum ((manner ((cat adv) (lex "quickly") (interrogative yes)))))))

(def-test how-adverb-embedded
  "How quickly Ruth opened the letter."
  ((cat clause)
   (mood wh-nominal)
   (scope {^ circum manner})
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (lex "Ruth"))) (affected ((cat common) (lex "letter")))))
   (circum ((manner ((cat adv) (lex "quickly") (interrogative yes)))))))

(def-test how-often
  "How often does Ruth sleep?"
  ((cat clause)
   (mood wh)
   (scope {^ circum frequency})
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (lex "Ruth")))))
   (circum ((frequency ((cat adv) (lex "often") (interrogative yes)))))))

(def-test how-long
  "How long did Ruth sleep?"
  ((cat clause)
   (mood wh)
   (scope {^ pred-modif duration})
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (lex "Ruth")))))
   (pred-modif ((duration ((cat adv) (lex "long") (interrogative yes)))))))

(def-test how-far
  "How far did Ruth run?"
  ((cat clause)
   (mood wh)
   (scope {^ pred-modif distance})
   (tense past)
   (proc ((type material) (effective no) (lex "run")))
   (partic ((agent ((cat proper) (lex "Ruth")))))
   (pred-modif ((distance ((cat adv) (lex "far") (interrogative yes)))))))

(def-test binder-np
  "Peter left the day Ruth arrived."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "leave")))
   (partic ((agent ((cat proper) (lex "Peter")))))
   (circum ((time ((cat clause)
                   (mood bound-adverbial)
                   (tense past)
                   (binder ((cat common) (lex "day")))
                   (proc ((type material) (effective no) (lex "arrive")))
                   (partic ((agent ((cat proper) (lex "Ruth")))))))))))

;; ============================================================
;; QUESTIONS AND RELATIVE CLAUSES
;; ============================================================
;; Ask, tell and give: dative-move-question and recipient-embedded in code/voice.lisp.
;; The question word is singular and third person (Who is tired?); an index that is shared with a
;; passive agent; passives without an agent.
;; The question keeps the preposition: On whom did Ruth depend?  It asks who for a conjunction or a
;; partitive with a person in it: person-inside in code/types.lisp.
;; Adverbials under scope: person-asked and make-qrel in code/adverbial.lisp.  The other
;; adverbials then stay at the end, if they have no position.

(def-test wh-dative
  "Who asked Peter to open the letter?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ lex-roles asker})
   (proc ((type lexical)
          (lex "ask")
          (subcat ((1 {^3 lex-roles asker})
                   (2 {^3 lex-roles asked})
                   (3 {^3 lex-roles event})))))
   (lex-roles ((asker ((animate yes)))
               (asked ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
               (event ((cat clause)
                       (mood to-infinitive)
                       (controlled {^ partic agent})
                       (proc ((type material) (lex "open")))
                       (partic ((agent ((index {^4 asked index})))
                                (affected ((cat common) (lex "letter")))))))))))

(def-test wh-dative-time
  "When did Ruth ask Peter to open the letter?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ circum time})
   (proc ((type lexical)
          (lex "ask")
          (subcat ((1 {^3 lex-roles asker})
                   (2 {^3 lex-roles asked})
                   (3 {^3 lex-roles event})))))
   (lex-roles ((asker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (asked ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
               (event ((cat clause)
                       (mood to-infinitive)
                       (controlled {^ partic agent})
                       (proc ((type material) (lex "open")))
                       (partic ((agent ((index {^4 asked index})))
                                (affected ((cat common) (lex "letter")))))))))))

(def-test wh-dative-tell
  "What did Peter tell Ruth?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic verbalization})
   (proc ((type verbal) (lex "tell")))
   (partic ((sayer ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (addressee ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (verbalization ((animate no)))))))

(def-test wh-recipient-what
  "What did Peter tell Ruth?"
  ((cat clause)
   (tense past)
   (mood wh)
   (scope {^ partic verbalization})
   (proc ((type verbal) (lex "tell")))
   (partic ((sayer ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (addressee ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (verbalization ((animate no)))))))

(def-test wh-recipient-whom
  "To whom did Peter tell the story?"
  ((cat clause)
   (tense past)
   (mood wh)
   (scope {^ partic addressee})
   (proc ((type verbal) (lex "tell")))
   (partic ((sayer ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (addressee ((animate yes)))
            (verbalization ((cat common) (lex "story")))))))

(def-test wh-recipient-whom-clause
  "Whom did Peter tell that Dan slept?"
  ((cat clause)
   (tense past)
   (mood wh)
   (scope {^ partic addressee})
   (proc ((type verbal) (lex "tell")))
   (partic ((sayer ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (addressee ((animate yes)))
            (verbalization ((cat clause)
                            (mood bound-nominal)
                            (tense past)
                            (proc ((type material) (effective no) (lex "sleep")))
                            (partic ((agent ((cat proper) (lex "Dan")))))))))))

(def-test wh-recipient-ask-whom
  "Whom did Ruth ask to open the letter?"
  ((cat clause)
   (tense past)
   (mood wh)
   (scope {^ lex-roles asked})
   (proc ((type lexical)
          (lex "ask")
          (subcat ((1 {^3 lex-roles asker})
                   (2 {^3 lex-roles asked})
                   (3 {^3 lex-roles event})))))
   (lex-roles ((asker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (asked ((animate yes)))
               (event ((cat clause)
                       (mood to-infinitive)
                       (controlled {^ partic agent})
                       (proc ((type material) (lex "open")))
                       (partic ((agent ((index {^4 asked index})))
                                (affected ((cat common) (lex "letter")))))))))))

(def-test wh-recipient-give
  "Who gave the book to Peter?"
  ((cat clause)
   (tense past)
   (mood wh)
   (scope {^ partic agent})
   (proc ((type composite) (relation-type possessive) (lex "give")))
   (partic ((agent ((animate yes)))
            (affected ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (possessor {^ affected})
            (possessed ((cat common) (lex "book")))))))

(def-test wh-recipient-give-yes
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

(def-test wh-recipient-passive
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

(def-test wh-recipient-embedded
  "Ann knows what Peter told Ruth."
  ((cat clause)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (lex "Ann")))
            (phenomenon ((cat clause)
                         (tense past)
                         (mood wh-nominal)
                         (scope {^ partic verbalization})
                         (proc ((type verbal) (lex "tell")))
                         (partic ((sayer ((cat proper)
                                          (animate yes)
                                          (gender masculine)
                                          (lex "Peter")))
                                  (addressee ((cat proper)
                                              (animate yes)
                                              (gender feminine)
                                              (lex "Ruth")))
                                  (verbalization ((animate no)))))))))))

(def-test wh-recipient-relative
  "The woman to whom Peter told the story."
  ((cat common)
   (lex "woman")
   (animate yes)
   (qualifier ((cat clause)
               (tense past)
               (scope {^ partic addressee})
               (proc ((type verbal) (lex "tell")))
               (partic ((sayer ((cat proper)
                                (animate yes)
                                (gender masculine)
                                (lex "Peter")))
                        (addressee ((animate yes)))
                        (verbalization ((cat common) (lex "story")))))))))

(def-test wh-recipient-relative-passive
  "The man who was given the book by Ruth."
  ((cat common)
   (lex "man")
   (animate yes)
   (qualifier ((cat clause)
               (tense past)
               (scope {^ partic affected})
               (agentless no)
               (proc ((type composite)
                      (relation-type possessive)
                      (lex "give")
                      (voice passive)))
               (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
                        (affected ((animate yes)))
                        (possessor {^ affected})
                        (possessed ((cat common) (lex "book")))))))))

(def-test passive-clause-object
  "Ruth was told by Peter that Dan slept."
  ((cat clause)
   (tense past)
   (agentless no)
   (proc ((type verbal) (lex "tell") (voice passive)))
   (partic ((sayer ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (addressee ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (verbalization ((cat clause)
                            (mood bound-nominal)
                            (tense past)
                            (proc ((type material) (effective no) (lex "sleep")))
                            (partic ((agent ((cat proper) (lex "Dan")))))))))))

(def-test passive-agent-index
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
                     (partic ((carrier ((cat personal-pronoun)
                                        (index {^5 partic agent index})))
                              (attribute ((cat ap) (lex "tired")))))))))))

(def-test passive-agent-index-pronoun
  "The letter was opened by him to please Ruth."
  ((cat clause)
   (tense past)
   (proc ((type material) (voice passive) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (gender masculine)))
            (affected ((cat common) (lex "letter")))))
   (circum ((purpose ((cat clause)
                      (mood to-infinitive)
                      (binder none)
                      (controlled {^ partic processor})
                      (proc ((type mental) (lex "please")))
                      (partic ((processor ((index {^5 partic agent index})))
                               (phenomenon ((cat proper)
                                            (animate yes)
                                            (gender feminine)
                                            (lex "Ruth")))))))))))

(def-test passive-agent-index-plural
  "The letter was opened by the girls because they lost their key."
  ((cat clause)
   (tense past)
   (proc ((type material) (voice passive) (lex "open")))
   (partic ((agent ((cat common) (number plural) (animate yes) (lex "girl")))
            (affected ((cat common) (lex "letter")))))
   (circum ((reason ((cat clause)
                     (position end)
                     (mood bound-adverbial)
                     (tense past)
                     (proc ((type material) (lex "lose")))
                     (partic ((agent ((cat personal-pronoun)
                                      (index {^5 partic agent index})))
                              (affected ((cat common)
                                         (lex "key")
                                         (possessor ((cat personal-pronoun)
                                                     (index {^6 partic agent index})))))))))))))

(def-test passive-agent-index-possessor
  "Her letter was opened by Ruth."
  ((cat clause)
   (tense past)
   (proc ((type material) (voice passive) (lex "open")))
   (partic ((agent ((cat proper) (gender feminine) (animate yes) (lex "Ruth")))
            (affected ((cat common)
                       (lex "letter")
                       (possessor ((cat personal-pronoun) (index {^3 agent index})))))))))

(def-test passive-agentless-question
  "What was opened?"
  ((cat clause)
   (mood wh)
   (scope {^ partic affected})
   (tense past)
   (proc ((type material) (voice passive) (lex "open")))
   (partic ((agent ((cat proper) (gender feminine) (animate yes) (lex "Ruth")))
            (affected ((cat common) (lex "letter") (animate no)))))
   (agentless yes)))

(def-test passive-agentless-relative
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

(def-test wh-passive-agent-index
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
                     (partic ((carrier ((cat personal-pronoun)
                                        (index {^5 partic agent index})))
                              (attribute ((cat ap) (lex "tired")))))))))))

(def-test wh-passive-agent-possessor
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

(def-test passive-agent-clause
  "Peter was surprised by Ruth's opening the letter."
  ((cat clause)
   (tense past)
   (proc ((type mental) (voice passive) (lex "surprise")))
   (partic ((processor ((cat clause)
                        (mood present-participle)
                        (proc ((type material) (lex "open")))
                        (partic ((agent ((cat proper)
                                         (animate yes)
                                         (gender feminine)
                                         (lex "Ruth")))
                                 (affected ((cat common) (lex "letter")))))))
            (phenomenon ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))))

(def-test passive-agent-that
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type mental) (voice passive) (lex "surprise")))
   (partic ((processor ((cat clause)
                        (mood bound-nominal-declarative)
                        (tense past)
                        (proc ((type material) (lex "open")))
                        (partic ((agent ((cat proper)
                                         (animate yes)
                                         (gender feminine)
                                         (lex "Ruth")))
                                 (affected ((cat common) (lex "letter")))))))
            (phenomenon ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))))

(def-test passive-agent-that-agentless
  "Peter was surprised."
  ((cat clause)
   (tense past)
   (agentless yes)
   (proc ((type mental) (voice passive) (lex "surprise")))
   (partic ((processor ((cat clause)
                        (mood bound-nominal-declarative)
                        (tense past)
                        (proc ((type material) (lex "open")))
                        (partic ((agent ((cat proper)
                                         (animate yes)
                                         (gender feminine)
                                         (lex "Ruth")))
                                 (affected ((cat common) (lex "letter")))))))
            (phenomenon ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))))

(def-test passive-agent-question
  "Peter was surprised by what Ruth opened."
  ((cat clause)
   (tense past)
   (proc ((type mental) (voice passive) (lex "surprise")))
   (partic ((processor ((cat clause)
                        (mood wh-nominal)
                        (tense past)
                        (scope {^ partic affected})
                        (proc ((type material) (lex "open")))
                        (partic ((agent ((cat proper)
                                         (animate yes)
                                         (gender feminine)
                                         (lex "Ruth")))
                                 (affected ((cat np)))))))
            (phenomenon ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))))

(def-test wh-conjunction
  "Who opened the letter?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic agent})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common)
                    (complex conjunction)
                    (distinct ~(((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))
                                ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter"))))))
            (affected ((cat common) (lex "letter")))))))

(def-test wh-partitive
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

(def-test wh-reflexive
  "Whom did Peter hurt?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "hurt")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat personal-pronoun) (case reflexive) (gender masculine)))))))

(def-test wh-lexical-preposition
  "On whom did Ruth depend?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ lex-roles influence})
   (proc ((type lexical)
          (lex "depend")
          (subcat ((1 {^3 lex-roles agent})
                   (2 {^3 lex-roles influence})
                   (2 ((cat pp) (prep ((lex "on")))))))))
   (lex-roles ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (influence ((cat pp)
                           (np ((cat proper)
                                (animate yes)
                                (gender masculine)
                                (lex "Peter")))))))))

(def-test who-first-person
  "Who's tired?"
  ((cat clause)
   (mood wh)
   (scope {^ partic carrier})
   (proc ((type ascriptive)))
   (partic ((carrier ((cat personal-pronoun) (person first)))
            (attribute ((cat ap) (lex "tired")))))))

(def-test who-himself
  "Who hurt himself?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic agent})
   (proc ((type material) (lex "hurt") (reflexive yes)))
   (partic ((agent ((cat common) (lex "boy") (animate yes) (gender masculine)))))))

(def-test who-by-whom
  "By whom was the letter opened?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic agent})
   (proc ((type material) (lex "open") (voice passive)))
   (partic ((agent ((cat personal-pronoun) (person first)))
            (affected ((cat common) (lex "letter")))))))

(def-test wh-duration
  "For how long did Ruth sleep in the kitchen?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ circum duration})
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "kitchen")))))))))

(def-test wh-duration-object
  "For how long did Ruth open the letter?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ circum duration})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test wh-distance
  "How far did Ruth sleep with Peter?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ circum distance})
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((accompaniment ((cat pp)
                            (prep ((lex "with")))
                            (np ((cat proper) (lex "Peter")))))))))

(def-test wh-with-whom
  "With whom did Ruth sleep?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ circum accompaniment})
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((accompaniment ((cat pp)
                            (prep ((lex "with")))
                            (np ((cat common) (lex "nurse")))))))))

(def-test wh-with-what
  "With what did Ruth sleep?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ circum accompaniment})
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((accompaniment ((animate no)))))))

(def-test wh-in-spite-of-what
  "In spite of what did Ruth sleep?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ circum concession})
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((concession ((cat pp) (np ((cat common) (lex "letter")))))))))

(def-test wh-instead-of-whom
  "Instead of whom did Ruth sleep?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ circum substitution})
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((substitution ((cat pp)
                           (np ((cat proper)
                                (animate yes)
                                (gender masculine)
                                (lex "Peter")))))))))

(def-test wh-about-whom
  "About whom did Ruth sleep?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ pred-modif matter})
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (pred-modif ((matter ((cat pp)
                         (np ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))))))

(def-test wh-to-whom
  "To whom did Ruth run?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ pred-modif destination})
   (proc ((type material) (effective no) (lex "run")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (pred-modif ((destination ((cat pp) (np ((cat common) (animate yes) (lex "nurse")))))))))

(def-test wh-without-whom
  "Without whom did Ruth sleep?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ circum accompaniment})
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((accompaniment ((accomp-polarity -)))))))

(def-test wh-stub-common
  "What did Ruth open?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (animate no)))))))

(def-test wh-stub-proper
  "Whom did Ruth see?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "see")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat proper) (animate yes)))))))

(def-test wh-stub-passive
  "By whom was the letter opened?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic agent})
   (proc ((type material) (voice passive) (lex "open")))
   (partic ((agent ((cat common) (animate yes))) (affected ((cat common) (lex "letter")))))))

(def-test wh-adverbial-order
  "Where did Ruth sleep on Monday?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ circum location})
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))))

(def-test wh-adverbial-order-two
  "What did Ruth open in the kitchen on Monday?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((animate no)))))
   (circum ((location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "kitchen")))))
            (time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))))

(def-test wh-adverbial-order-embedded
  "Peter knows what Ruth opened in the kitchen on Monday."
  ((cat clause)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood wh-nominal)
                         (tense past)
                         (scope {^ partic affected})
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((animate no)))))
                         (circum ((location ((cat pp)
                                             (prep ((lex "in")))
                                             (np ((cat common) (lex "kitchen")))))
                                  (time ((cat pp)
                                         (prep ((lex "on")))
                                         (np ((cat proper) (lex "Monday")))))))))))))

(def-test relative-adverbial-order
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
               (circum ((location ((cat pp)
                                   (prep ((lex "in")))
                                   (np ((cat common) (lex "kitchen")))))
                        (time ((cat pp)
                               (prep ((lex "on")))
                               (np ((cat proper) (lex "Monday")))))))))))

(def-test relative-stub
  "The nurse who opened the letter."
  ((cat common)
   (lex "nurse")
   (animate yes)
   (qualifier ((cat clause)
               (mood relative)
               (tense past)
               (scope {^ partic agent})
               (proc ((type material) (lex "open")))
               (partic ((agent ((cat np))) (affected ((cat common) (lex "letter")))))))))

(def-test relative-stub-conjoined
  "The bear, which bites people and which sleeps."
  ((cat common)
   (lex "bear")
   (qualifier ((cat clause)
               (complex conjunction)
               (distinct ~(((cat clause)
                            (restrictive no)
                            (scope {^ partic agent})
                            (proc ((type material) (lex "bite")))
                            (partic ((agent ((cat common)))
                                     (affected ((cat common)
                                                (countable no)
                                                (lex "people"))))))
                           ((cat clause)
                            (restrictive no)
                            (scope {^ partic agent})
                            (proc ((type material) (effective no) (lex "sleep")))
                            (partic ((agent ((cat common))))))))))))

(def-test relative-where
  "The garden where Ruth slept."
  ((cat common)
   (lex "garden")
   (qualifier ((cat clause)
               (mood relative)
               (tense past)
               (scope {^ circum location})
               (proc ((type material) (effective no) (lex "sleep")))
               (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))))

(def-test relative-during-which
  "The day during which Ruth slept."
  ((cat common)
   (lex "day")
   (qualifier ((cat clause)
               (mood relative)
               (tense past)
               (scope {^ circum duration})
               (proc ((type material) (effective no) (lex "sleep")))
               (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))))

(def-test relative-with-which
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

(def-test relative-about-which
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

(def-test relative-to-whom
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
                                          (np ((cat common)
                                               (animate yes)
                                               (index {^6 semantics index})))))))))))

(def-test relative-like-which
  "A bird like which Ruth sings."
  ((cat common)
   (definite no)
   (lex "bird")
   (qualifier ((cat clause)
               (restrictive yes)
               (scope {^ pred-modif comparison})
               (proc ((type material) (effective no) (lex "sing")))
               (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
               (pred-modif ((comparison ((cat pp)
                                         (np ((cat common) (index {^6 semantics index})))))))))))

(def-test relative-manner-predicate
  "The way in which Ruth slept."
  ((cat common)
   (lex "way")
   (qualifier ((cat clause)
               (restrictive yes)
               (tense past)
               (scope {^ pred-modif manner})
               (proc ((type material) (effective no) (lex "sleep")))
               (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))))

(def-test relative-like-whom
  "The nurse like whom Ruth sang."
  ((cat common)
   (lex "nurse")
   (animate yes)
   (qualifier ((cat clause)
               (restrictive yes)
               (tense past)
               (scope {^ pred-modif comparison})
               (proc ((type material) (effective no) (lex "sing")))
               (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))))

(def-test relative-near-which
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

(def-test relative-after-which
  "The meeting after which Ruth slept."
  ((cat common)
   (lex "meeting")
   (qualifier ((cat clause)
               (restrictive yes)
               (tense past)
               (scope {^ circum time})
               (proc ((type material) (effective no) (lex "sleep")))
               (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
               (circum ((time ((cat pp)
                               (prep ((lex "after")))
                               (np ((cat common) (index {^6 semantics index})))))))))))

(def-test relative-with-which-manner
  "The care with which Ruth opened the letter."
  ((cat common)
   (lex "care")
   (qualifier ((cat clause)
               (restrictive yes)
               (tense past)
               (scope {^ circum manner})
               (proc ((type material) (lex "open")))
               (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
                        (affected ((cat common) (lex "letter")))))
               (circum ((manner ((cat pp)
                                 (prep ((lex "with")))
                                 (np ((cat common) (index {^6 semantics index})))))))))))

(def-test relative-in-which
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

(def-test relative-for-which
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

;; ============================================================
;; WHICH, WHOSE, HOW MANY
;; ============================================================
;; (interrogative yes) in the noun phrase under the scope: the noun phrase itself is the question.
;; Which is the default; what with (selective no); whose with (possessive yes); how many or how much with
;; (quantitative yes).  With (partitive yes): which of the letters, how many of them.
;; The scope is the noun phrase or the prepositional phrase that it is in, never the possessor alone.
;; code/mood.lisp (displaced-itself), code/np.lisp (question-word), code/types.lisp (asks).

(def-test wh-determiner
  "Which letter did Ruth open?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter") (interrogative yes) (selective yes)))))))

(def-test which-subject
  "Which nurse opened the letter?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic agent})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common) (lex "nurse") (interrogative yes) (animate yes)))
            (affected ((cat common) (lex "letter")))))))

(def-test which-plural
  "Which nurses are tired?"
  ((cat clause)
   (mood wh)
   (tense present)
   (scope {^ partic carrier})
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common) (lex "nurse") (interrogative yes) (number plural)))
            (attribute ((cat ap) (lex "tired")))))))

(def-test what-noun
  "What letter did Ruth open?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter") (interrogative yes) (selective no)))))))

(def-test whose-noun
  "Whose letter did Ruth open?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter") (interrogative yes) (possessive yes)))))))

(def-test whose-noun-possessor
  "Whose letter did Ruth open?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter") (possessor ((cat question-pronoun)))))))))

(def-test whose-mother
  "Whose mother's letter did Ruth open?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common)
                       (lex "letter")
                       (possessor ((cat common)
                                   (lex "mother")
                                   (interrogative yes)
                                   (possessive yes)))))))))

(def-test which-possessor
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

(def-test which-modifiers
  "Which old letter that Peter sent did Ruth open?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common)
                       (lex "letter")
                       (interrogative yes)
                       (describer ((lex "old")))
                       (qualifier ((cat clause)
                                   (mood relative)
                                   (restrictive yes)
                                   (tense past)
                                   (scope {^ partic affected})
                                   (proc ((type material) (lex "send")))
                                   (partic ((agent ((cat proper)
                                                    (animate yes)
                                                    (gender masculine)
                                                    (lex "Peter")))
                                            (affected ((cat common)))))))))))))

(def-test which-in-qualifier
  "The letter of which nurse did Ruth open?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common)
                       (lex "letter")
                       (qualifier ((cat pp)
                                   (prep ((lex "of")))
                                   (np ((cat common) (lex "nurse") (interrogative yes)))))))))))

(def-test which-name
  "Which Ruth did Peter see?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic phenomenon})
   (proc ((type mental) (lex "see")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat proper) (lex "Ruth") (interrogative yes)))))))

(def-test which-two
  "Which two letters did Ruth open?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common)
                       (lex "letter")
                       (interrogative yes)
                       (cardinal ((value 2)))))))))

(def-test which-few
  "Which few letters did Ruth open?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common)
                       (lex "letter")
                       (interrogative yes)
                       (selective yes)
                       (orientation -)))))))

(def-test which-other
  "Which other letters did Ruth open?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common)
                       (lex "letter")
                       (interrogative yes)
                       (status "other")
                       (number plural)))))))

(def-test which-two-alone
  "Which two did Ruth open?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (interrogative yes) (cardinal ((value 2)))))))))

(def-test whose-alone
  "Whose did Ruth open?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (interrogative yes) (possessive yes)))))))

(def-test how-many
  "How many letters did Ruth open?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter") (interrogative yes) (quantitative yes)))))))

(def-test how-many-degree
  "How many letters did Ruth open?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common)
                       (lex "letter")
                       (interrogative yes)
                       (degree +)
                       (orientation +)
                       (number plural)))))))

(def-test how-much
  "How much butter did Ruth eat?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "eat")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common)
                       (lex "butter")
                       (interrogative yes)
                       (quantitative yes)
                       (countable no)))))))

(def-test how-much-alone
  "How much did Ruth eat?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "eat")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (interrogative yes) (quantitative yes) (countable no)))))))

(def-test how-few
  "How few letters did Ruth open?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter") (interrogative yes) (orientation -)))))))

(def-test how-little
  "How little butter did Ruth eat?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "eat")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common)
                       (lex "butter")
                       (interrogative yes)
                       (orientation -)
                       (countable no)))))))

(def-test how-many-more
  "How many more letters did Ruth open?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common)
                       (lex "letter")
                       (interrogative yes)
                       (degree +)
                       (orientation +)
                       (comparative yes)))))))

(def-test how-many-other
  "How many other letters did Ruth open?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common)
                       (lex "letter")
                       (interrogative yes)
                       (status "other")
                       (quantitative yes)))))))

(def-test how-many-there
  "How many letters are there?"
  ((cat clause)
   (mood wh)
   (tense present)
   (scope {^ partic located})
   (proc ((type existential)))
   (partic ((located ((cat common)
                      (lex "letter")
                      (interrogative yes)
                      (degree +)
                      (orientation +)
                      (number plural)))))))

(def-test how-many-cups
  "How many cups of tea did Ruth drink?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "drink")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat partitive)
                       (part ((cat common)
                              (lex "cup")
                              (interrogative yes)
                              (quantitative yes)))
                       (part-of ((cat common) (lex "tea") (countable no) (definite no)))))))))

(def-test which-of
  "Which of the letters did Ruth open?"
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
                       (number plural)))))))

(def-test which-of-my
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

(def-test which-of-them
  "Which of them did Ruth open?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat personal-pronoun)
                       (number plural)
                       (partitive yes)
                       (interrogative yes)))))))

(def-test which-of-the-two
  "Which of the two letters did Ruth open?"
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
                       (cardinal ((value 2)))))))))

(def-test which-two-of
  "Which two of my letters did Ruth open?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat partitive)
                       (part ((cat common) (interrogative yes) (cardinal ((value 2)))))
                       (part-of ((cat common)
                                 (lex "letter")
                                 (number plural)
                                 (possessor ((cat personal-pronoun) (person first)))))))))))

(def-test how-many-of-indefinite
  "How many of the letters did Ruth open?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common)
                       (lex "letter")
                       (interrogative yes)
                       (quantitative yes)
                       (partitive yes)
                       (definite no)))))))

(def-test how-many-of-these
  "How many of these letters did Ruth open?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common)
                       (lex "letter")
                       (interrogative yes)
                       (quantitative yes)
                       (partitive yes)
                       (number plural)
                       (distance near)))))))

(def-test which-of-us
  "Which of us opened the letter?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic agent})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat personal-pronoun)
                    (person first)
                    (number plural)
                    (partitive yes)
                    (interrogative yes)))
            (affected ((cat common) (lex "letter")))))))

(def-test which-two-of-them
  "Which two of them did Ruth open?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat partitive)
                       (part ((cat common) (interrogative yes) (cardinal ((value 2)))))
                       (part-of ((cat personal-pronoun) (number plural)))))))))

(def-test how-many-of-us
  "How many of us opened the letter?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic agent})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat partitive)
                    (part ((cat common) (interrogative yes) (quantitative yes)))
                    (part-of ((cat personal-pronoun) (person first) (number plural)))))
            (affected ((cat common) (lex "letter")))))))

(def-test two-of-whom
  "Two of whom opened the letter?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic agent})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat partitive)
                    (part ((cat common) (definite no) (cardinal ((value 2)))))
                    (part-of ((cat question-pronoun) (animate yes) (number plural)))))
            (affected ((cat common) (lex "letter")))))))

(def-test how-many-of-them
  "How many of them did Ruth open?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat personal-pronoun)
                       (number plural)
                       (partitive yes)
                       (interrogative yes)
                       (quantitative yes)))))))

(def-test how-much-of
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
                       (possessor ((cat proper)
                                   (animate yes)
                                   (gender feminine)
                                   (lex "Ruth")))))))))

(def-test how-much-of-it
  "How much of it did Ruth eat?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "eat")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat personal-pronoun)
                       (number singular)
                       (partitive yes)
                       (interrogative yes)
                       (quantitative yes)))))))

(def-test what-kind-of
  "What kind of letter did Ruth open?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat partitive)
                       (part ((cat common)
                              (lex "kind")
                              (interrogative yes)
                              (selective no)))
                       (part-of ((cat common) (lex "letter") (countable no) (definite no)))))))))

(def-test which-of-mass
  "<fail>"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "eat")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common)
                       (lex "butter")
                       (interrogative yes)
                       (partitive yes)
                       (countable no)
                       (possessor ((cat proper)
                                   (animate yes)
                                   (gender feminine)
                                   (lex "Ruth")))))))))

(def-test which-mass
  "Which butter did Ruth eat?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "eat")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "butter") (interrogative yes) (countable no)))))))

(def-test which-of-singular
  "<fail>"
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
                       (number singular)))))))

(def-test which-location
  "In which garden did Ruth sleep?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ circum location})
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((location ((cat pp)
                       (prep ((lex "in")))
                       (np ((cat common) (lex "garden") (interrogative yes)))))))))

(def-test which-location-np
  "Which garden did Ruth sleep in?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ circum location np})
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((location ((cat pp)
                       (prep ((lex "in")))
                       (np ((cat common) (lex "garden") (interrogative yes)))))))))

(def-test whose-location
  "In whose garden did Ruth sleep?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ circum location})
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((location ((cat pp)
                       (prep ((lex "in")))
                       (np ((cat common)
                            (lex "garden")
                            (interrogative yes)
                            (possessive yes)))))))))

(def-test which-recipient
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

(def-test which-two-recipients
  "To which two of my nurses did Peter send the letter?"
  ((cat clause)
   (mood wh)
   (scope {^ partic possessor})
   (tense past)
   (proc ((type composite) (relation-type possessive) (lex "send")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected {^ possessor})
            (possessor ((cat partitive)
                        (part ((cat common) (interrogative yes) (cardinal ((value 2)))))
                        (part-of ((cat common)
                                  (lex "nurse")
                                  (number plural)
                                  (possessor ((cat personal-pronoun) (person first)))))))
            (possessed ((cat common) (lex "letter")))))
   (dative-move no)))

(def-test which-agent
  "By which nurse was the letter opened?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic agent})
   (proc ((type material) (voice passive) (lex "open")))
   (partic ((agent ((cat common) (lex "nurse") (interrogative yes) (animate yes)))
            (affected ((cat common) (lex "letter")))))))

(def-test which-two-agents
  "By which two of my nurses was the letter opened?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic agent})
   (proc ((type material) (voice passive) (lex "open")))
   (partic ((agent ((cat partitive)
                    (part ((cat common) (interrogative yes) (cardinal ((value 2)))))
                    (part-of ((cat common)
                              (lex "nurse")
                              (number plural)
                              (possessor ((cat personal-pronoun) (person first)))))))
            (affected ((cat common) (lex "letter")))))))

(def-test which-place
  "Which town did Ruth go to?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ lex-roles place})
   (proc ((type lexical)
          (lex "go")
          (subcat ((1 {^3 lex-roles agent})
                   (1 ((cat np)))
                   (2 ((cat pp) (prep ((lex "to"))) (np {^4 lex-roles place})))))))
   (lex-roles ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (place ((cat common) (lex "town") (interrogative yes)))))))

(def-test which-attribute
  "What color is the door?"
  ((cat clause)
   (mood wh)
   (tense present)
   (scope {^ partic attribute})
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common) (lex "door")))
            (attribute ((cat common) (lex "color") (interrogative yes) (selective no)))))))

(def-test which-identifier
  "Whose letter is this?"
  ((cat clause)
   (mood wh)
   (tense present)
   (scope {^ partic identifier})
   (proc ((type ascriptive) (mode equative)))
   (partic ((identified ((cat demonstrative-pronoun) (distance near)))
            (identifier ((cat common) (lex "letter") (interrogative yes) (possessive yes)))))))

(def-test which-time
  "At what time did Ruth sleep?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ circum time})
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat pp)
                   (prep ((lex "at")))
                   (np ((cat common) (lex "time") (interrogative yes) (selective no)))))))))

(def-test which-day
  "Which day did Ruth sleep?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ circum time})
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat common) (lex "day") (interrogative yes)))))))

(def-test which-adjective
  "Which nurse is Ruth proud of?"
  ((cat clause)
   (mood wh)
   (tense present)
   (scope {^ partic attribute qualifier np})
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat ap)
                        (lex "proud")
                        (qualifier ((cat pp)
                                    (prep ((lex "of")))
                                    (np ((cat common) (lex "nurse") (interrogative yes)))))))))))

(def-test which-means
  "By which train did Ruth come?"
  ((cat clause)
   (mood wh)
   (scope {^ pred-modif means})
   (tense past)
   (proc ((type material) (effective no) (lex "come")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (pred-modif ((means ((cat pp) (np ((cat common) (lex "train") (interrogative yes)))))))))

(def-test how-many-hours
  "How many hours did Ruth sleep?"
  ((cat clause)
   (mood wh)
   (scope {^ pred-modif duration})
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (pred-modif ((duration ((cat common)
                           (lex "hour")
                           (interrogative yes)
                           (quantitative yes)))))))

(def-test which-and-which
  "Which nurse and which doctor opened the letter?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic agent})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common)
                    (complex conjunction)
                    (conjunction ((lex "and")))
                    (distinct ~(((cat common) (lex "nurse") (interrogative yes))
                                ((cat common) (lex "doctor") (interrogative yes))))))
            (affected ((cat common) (lex "letter")))))))

(def-test which-or
  "Which letter or parcel did Ruth open?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common)
                       (interrogative yes)
                       (head ((cat np-head)
                              (complex conjunction)
                              (conjunction ((lex "or")))
                              (distinct ~(((lex "letter")) ((lex "parcel"))))))))))))

(def-test which-or-pp
  "In which garden or on which roof did Ruth sleep?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ circum location})
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((location ((cat pp)
                       (complex conjunction)
                       (conjunction ((lex "or")))
                       (distinct ~(((cat pp)
                                    (prep ((lex "in")))
                                    (np ((cat common) (lex "garden") (interrogative yes))))
                                   ((cat pp)
                                    (prep ((lex "on")))
                                    (np ((cat common) (lex "roof") (interrogative yes))))))))))))

(def-test who-which
  "Who opened which letter?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic agent})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter") (interrogative yes)))))))

(def-test which-which
  "Which nurse opened which letter?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic agent})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common) (lex "nurse") (interrogative yes) (animate yes)))
            (affected ((cat common) (lex "letter") (interrogative yes)))))))

(def-test which-how-many
  "Which nurse opened how many letters?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic agent})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common) (lex "nurse") (interrogative yes) (animate yes)))
            (affected ((cat common)
                       (lex "letter")
                       (interrogative yes)
                       (degree +)
                       (orientation +)
                       (number plural)))))))

(def-test who-what-whom-when
  "Who did what to whom when?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ lex-roles agent})
   (proc ((type lexical)
          (lex "do")
          (subcat ((1 {^3 lex-roles agent})
                   (2 {^3 lex-roles thing})
                   (3 {^3 lex-roles person})
                   (1 ((cat np)))
                   (2 ((cat np)))
                   (3 ((cat pp) (prep ((lex "to")))))))))
   (lex-roles ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (thing ((cat question-pronoun) (animate no)))
               (person ((np ((cat question-pronoun) (animate yes)))))))
   (circum ((time ((cat adv) (lex "when")))))))

(def-test which-negative
  "Which letter didn't Ruth open?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter") (interrogative yes)))))
   (polarity negative)))

(def-test which-long-distance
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
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common)
                                             (lex "letter")
                                             (interrogative yes)))))))))))

(def-test which-long-distance-pp
  "In which garden do you think Ruth slept?"
  ((cat clause)
   (mood wh)
   (tense present)
   (scope {^ partic phenomenon circum location})
   (proc ((type mental) (lex "think") (transitive yes)))
   (partic ((processor ((cat personal-pronoun) (person second)))
            (phenomenon ((cat clause)
                         (mood bound-nominal)
                         (binder ((lex "")))
                         (tense past)
                         (proc ((type material) (effective no) (lex "sleep")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))))
                         (circum ((location ((cat pp)
                                             (prep ((lex "in")))
                                             (np ((cat common)
                                                  (lex "garden")
                                                  (interrogative yes)))))))))))))

(def-test which-long-distance-recipient
  "To which nurse does Dan think Peter sent the letter?"
  ((cat clause)
   (mood wh)
   (tense present)
   (scope {^ partic phenomenon partic possessor})
   (proc ((type mental) (lex "think") (object-clause that) (transitive yes)))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Dan")))
            (phenomenon ((cat clause)
                         (mood bound-nominal)
                         (binder ((lex "")))
                         (tense past)
                         (proc ((type composite) (relation-type possessive) (lex "send")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender masculine)
                                          (lex "Peter")))
                                  (affected {^ possessor})
                                  (possessor ((cat common)
                                              (lex "nurse")
                                              (animate yes)
                                              (interrogative yes)))
                                  (possessed ((cat common) (lex "letter")))))))))))

(def-test who-long-distance-recipient
  "To whom does Dan think Peter sent the letter?"
  ((cat clause)
   (mood wh)
   (tense present)
   (scope {^ partic phenomenon partic possessor})
   (proc ((type mental) (lex "think") (object-clause that) (transitive yes)))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Dan")))
            (phenomenon ((cat clause)
                         (mood bound-nominal)
                         (binder ((lex "")))
                         (tense past)
                         (proc ((type composite) (relation-type possessive) (lex "send")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender masculine)
                                          (lex "Peter")))
                                  (affected {^ possessor})
                                  (possessor ((cat common) (lex "nurse") (animate yes)))
                                  (possessed ((cat common) (lex "letter")))))
                         (dative-move no)))))))

(def-test which-long-distance-number
  "In which two of my gardens does Dan think Peter slept?"
  ((cat clause)
   (mood wh)
   (tense present)
   (scope {^ partic phenomenon circum location})
   (proc ((type mental) (lex "think") (object-clause that) (transitive yes)))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Dan")))
            (phenomenon ((cat clause)
                         (mood bound-nominal)
                         (binder ((lex "")))
                         (tense past)
                         (proc ((type material) (effective no) (lex "sleep")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender masculine)
                                          (lex "Peter")))))
                         (circum ((location ((cat pp)
                                             (prep ((lex "in")))
                                             (np ((cat partitive)
                                                  (part ((cat common)
                                                         (definite no)
                                                         (cardinal ((value 2)))
                                                         (interrogative yes)))
                                                  (part-of ((cat common)
                                                            (lex "garden")
                                                            (number plural)
                                                            (possessor ((cat personal-pronoun)
                                                                        (person first)))))))))))))))))

(def-test which-embedded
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
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common)
                                             (lex "letter")
                                             (interrogative yes)))))))))))

(def-test which-embedded-pp
  "Peter knows in which garden Ruth slept."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood wh-nominal)
                         (tense past)
                         (scope {^ circum location})
                         (proc ((type material) (effective no) (lex "sleep")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))))
                         (circum ((location ((cat pp)
                                             (prep ((lex "in")))
                                             (np ((cat common)
                                                  (lex "garden")
                                                  (interrogative yes)))))))))))))

(def-test which-embedded-one
  "They were amazed at which one they chose."
  ((cat clause)
   (tense past)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat personal-pronoun) (number plural)))
            (attribute ((cat ap)
                        (lex "amazed")
                        (qualifier ((cat pp)
                                    (prep ((lex "at")))
                                    (np ((cat clause)
                                         (mood wh-nominal)
                                         (tense past)
                                         (scope {^ partic affected})
                                         (proc ((type material) (lex "choose")))
                                         (partic ((agent ((cat personal-pronoun)
                                                          (number plural)))
                                                  (affected ((cat common)
                                                             (lex "one")
                                                             (interrogative yes)))))))))))))))

(def-test how-many-embedded
  "I couldn't believe how many people understood."
  ((cat clause)
   (tense present)
   (polarity negative)
   (epistemic-modality "could")
   (proc ((type mental) (lex "believe")))
   (partic ((processor ((cat personal-pronoun) (person first)))
            (phenomenon ((cat clause)
                         (mood wh-nominal)
                         (tense past)
                         (scope {^ partic processor})
                         (proc ((type mental) (transitive no) (lex "understand")))
                         (partic ((processor ((cat common)
                                              (lex "person")
                                              (interrogative yes)
                                              (degree +)
                                              (orientation +)
                                              (number plural)))))))))))

(def-test which-infinitive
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
                                  (affected ((cat common)
                                             (lex "letter")
                                             (interrogative yes)))))))))))

(def-test how-many-infinitive
  "Ruth knows how many letters to open."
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
                                  (affected ((cat common)
                                             (lex "letter")
                                             (interrogative yes)
                                             (quantitative yes)))))))))))

(def-test what-infinitive
  "Ruth knows what to open."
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
                                  (affected ((cat common) (animate no)))))))))))

(def-test how-infinitive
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

(def-test where-infinitive
  "Ruth knows where to sleep."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (phenomenon ((cat clause)
                         (mood wh-infinitive)
                         (scope {^ circum location})
                         (controlled {^ partic agent})
                         (proc ((type material) (effective no) (lex "sleep")))
                         (partic ((agent ((index {^4 processor index})))))))))))

(def-test which-infinitive-pp
  "Ruth knows in which garden to sleep."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (phenomenon ((cat clause)
                         (mood wh-infinitive)
                         (scope {^ circum location})
                         (controlled {^ partic agent})
                         (proc ((type material) (effective no) (lex "sleep")))
                         (partic ((agent ((index {^4 processor index})))))
                         (circum ((location ((cat pp)
                                             (prep ((lex "in")))
                                             (np ((cat common)
                                                  (lex "garden")
                                                  (interrogative yes)))))))))))))

(def-test which-infinitive-recipient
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

(def-test which-infinitive-negative
  "Ruth knows which letter not to open."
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
                                  (affected ((cat common)
                                             (lex "letter")
                                             (interrogative yes)))))
                         (polarity negative)))))))

(def-test which-infinitive-subject
  "Which letter to open is the question."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive) (mode equative)))
   (partic ((identified ((cat clause)
                         (mood wh-infinitive)
                         (scope {^ partic affected})
                         (controlled {^ partic agent})
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((animate yes)))
                                  (affected ((cat common)
                                             (lex "letter")
                                             (interrogative yes)))))))
            (identifier ((cat common) (lex "question")))))))

(def-test which-infinitive-noun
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

(def-test which-infinitive-adjective
  "Ruth is not sure which letter to open."
  ((cat clause)
   (tense present)
   (polarity negative)
   (formality formal)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat ap)
                        (lex "sure")
                        (qualifier ((cat clause)
                                    (mood wh-infinitive)
                                    (scope {^ partic affected})
                                    (controlled {^ partic agent})
                                    (proc ((type material) (lex "open")))
                                    (partic ((agent ((animate yes)))
                                             (affected ((cat common)
                                                        (lex "letter")
                                                        (interrogative yes)))))))))))))

(def-test how-infinitive-told
  "Peter told Ruth how to open the letter."
  ((cat clause)
   (tense past)
   (proc ((type lexical)
          (lex "tell")
          (subcat ((1 {^3 lex-roles teller})
                   (2 {^3 lex-roles told})
                   (3 {^3 lex-roles event})))))
   (lex-roles ((teller ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
               (told ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (event ((cat clause)
                       (mood wh-infinitive)
                       (scope {^ circum manner})
                       (controlled {^ partic agent})
                       (proc ((type material) (lex "open")))
                       (partic ((agent ((index {^4 told index})))
                                (affected ((cat common) (lex "letter")))))))))))

(def-test how-infinitive-and
  "Ruth knows how to open the letter and where to sleep."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (phenomenon ((cat clause)
                         (complex conjunction)
                         (distinct ~(((cat clause)
                                      (mood wh-infinitive)
                                      (scope {^ circum manner})
                                      (controlled {^ partic agent})
                                      (proc ((type material) (lex "open")))
                                      (partic ((agent ((index {^8 processor index})))
                                               (affected ((cat common) (lex "letter"))))))
                                     ((cat clause)
                                      (mood wh-infinitive)
                                      (scope {^ circum location})
                                      (controlled {^ partic agent})
                                      (proc ((type material) (effective no) (lex "sleep")))
                                      (partic ((agent ((index {^8 processor index}))))))))))))))

(def-test whichever
  "Ruth opened whichever letter Peter sent."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat clause)
                       (mood wh-ever-nominal)
                       (tense past)
                       (scope {^ partic affected})
                       (proc ((type material) (lex "send")))
                       (partic ((agent ((cat proper)
                                        (animate yes)
                                        (gender masculine)
                                        (lex "Peter")))
                                (affected ((cat common)
                                           (lex "letter")
                                           (interrogative yes)))))))))))

(def-test whichever-of
  "Ruth opened whichever of the letters Peter sent."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat clause)
                       (mood wh-ever-nominal)
                       (tense past)
                       (scope {^ partic affected})
                       (proc ((type material) (lex "send")))
                       (partic ((agent ((cat proper)
                                        (animate yes)
                                        (gender masculine)
                                        (lex "Peter")))
                                (affected ((cat common)
                                           (lex "letter")
                                           (partitive yes)
                                           (interrogative yes)))))))))))

(def-test however-many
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
                       (partic ((agent ((cat proper)
                                        (animate yes)
                                        (gender masculine)
                                        (lex "Peter")))
                                (affected ((cat common)
                                           (lex "letter")
                                           (interrogative yes)
                                           (degree +)
                                           (orientation +)
                                           (number plural)))))))))))

(def-test whosever
  "Ruth kept whosever letter Peter opened."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "keep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat clause)
                       (mood wh-ever-nominal)
                       (tense past)
                       (scope {^ partic affected})
                       (proc ((type material) (lex "open")))
                       (partic ((agent ((cat proper)
                                        (animate yes)
                                        (gender masculine)
                                        (lex "Peter")))
                                (affected ((cat common)
                                           (lex "letter")
                                           (interrogative yes)
                                           (possessive yes)))))))))))

(def-test whichever-possessor
  "Ruth kept whichever nurse's letter Peter opened."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "keep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat clause)
                       (mood wh-ever-nominal)
                       (tense past)
                       (scope {^ partic affected})
                       (proc ((type material) (lex "open")))
                       (partic ((agent ((cat proper)
                                        (animate yes)
                                        (gender masculine)
                                        (lex "Peter")))
                                (affected ((cat common)
                                           (lex "letter")
                                           (possessor ((cat common)
                                                       (lex "nurse")
                                                       (animate yes)
                                                       (interrogative yes)))))))))))))

(def-test whichever-two-of
  "Ruth kept whichever two of my letters Peter opened."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "keep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat clause)
                       (mood wh-ever-nominal)
                       (tense past)
                       (scope {^ partic affected})
                       (proc ((type material) (lex "open")))
                       (partic ((agent ((cat proper)
                                        (animate yes)
                                        (gender masculine)
                                        (lex "Peter")))
                                (affected ((cat partitive)
                                           (part ((cat common)
                                                  (definite no)
                                                  (cardinal ((value 2) (digit no)))
                                                  (interrogative yes)))
                                           (part-of ((cat common)
                                                     (lex "letter")
                                                     (number plural)
                                                     (possessor ((cat personal-pronoun)
                                                                 (person first)))))))))))))))

(def-test whichever-recipient
  "To whichever sister Peter sent the book."
  ((cat clause)
   (mood wh-ever-nominal)
   (tense past)
   (scope {^ partic possessor})
   (proc ((type composite) (relation-type possessive) (lex "send")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected {^ possessor})
            (possessor ((cat common) (lex "sister") (animate yes) (interrogative yes)))
            (possessed ((cat common) (lex "book")))))))

(def-test wherever
  "Wherever Peter slept."
  ((cat clause)
   (mood wh-ever-nominal)
   (tense past)
   (scope {^ circum location})
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
   (circum ((location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))))))

(def-test whose-scope
  "<fail>"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected possessor})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common)
                       (lex "letter")
                       (possessor ((cat common) (lex "nurse")))))))))

;; ============================================================
;; QUESTIONS AND RELATIVE CLAUSES ABOUT SOME OF THE LETTERS
;; ============================================================
;; The scope can be a partitive, or have (partitive yes), a number or modifiers.  The pronoun agrees
;; with it, but has none of these: Who opened the letter?, for some of the nurses opened it.
;; code/mood.lisp (syntax-of-scoper), code/gr-modular.lisp (type-of-np-gap).
;; A phrase with the relative pronoun inside is in front as a whole: the nurses, one of whom slept.
;; code/mood.lisp (relative-pronoun, relative-itself), code/types.lisp (relative-part).

(def-test scope-two-of
  "What did Ruth open?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat partitive)
                       (part ((cat common) (definite no) (cardinal ((value 2)))))
                       (part-of ((cat common) (lex "letter") (number plural)))))))))

(def-test scope-some-of-persons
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

(def-test scope-two-of-agent
  "By whom was the letter opened?"
  ((cat clause)
   (mood wh)
   (scope {^ partic agent})
   (tense past)
   (proc ((type material) (voice passive) (lex "open")))
   (partic ((agent ((cat partitive)
                    (part ((cat common) (definite no) (cardinal ((value 2)))))
                    (part-of ((cat common) (lex "nurse") (number plural) (animate yes)))))
            (affected ((cat common) (lex "letter")))))))

(def-test scope-two-of-recipient
  "To whom did Peter send the letter?"
  ((cat clause)
   (mood wh)
   (scope {^ partic possessor})
   (tense past)
   (proc ((type composite) (relation-type possessive) (lex "send")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected {^ possessor})
            (possessor ((cat partitive)
                        (part ((cat common) (definite no) (cardinal ((value 2)))))
                        (part-of ((cat common)
                                  (lex "nurse")
                                  (number plural)
                                  (animate yes)))))
            (possessed ((cat common) (lex "letter")))))
   (dative-move no)))

(def-test relative-two-of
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
                        (affected ((cat partitive)
                                   (part ((cat common)
                                          (definite no)
                                          (cardinal ((value 2)))))
                                   (part-of ((cat common) (lex "letter") (number plural)))))))))))

(def-test relative-some-of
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

(def-test relative-some-of-persons
  "The nurses who opened the letter."
  ((cat common)
   (lex "nurse")
   (number plural)
   (qualifier ((cat clause)
               (mood relative)
               (tense past)
               (scope {^ partic agent})
               (proc ((type material) (lex "open")))
               (partic ((agent ((cat common)
                                (lex "nurse")
                                (animate yes)
                                (partitive yes)
                                (number plural)
                                (orientation +)))
                        (affected ((cat common) (lex "letter")))))))))

(def-test relative-two-of-agent
  "The nurses by whom the letter was opened."
  ((cat common)
   (lex "nurse")
   (animate yes)
   (number plural)
   (qualifier ((cat clause)
               (mood relative)
               (scope {^ partic agent})
               (tense past)
               (proc ((type material) (voice passive) (lex "open")))
               (partic ((agent ((cat partitive)
                                (part ((cat common) (definite no) (cardinal ((value 2)))))
                                (part-of ((cat common)
                                          (lex "nurse")
                                          (number plural)
                                          (animate yes)))))
                        (affected ((cat common) (lex "letter")))))))))

(def-test relative-two-of-recipient
  "The nurses to whom Peter sent the letter."
  ((cat common)
   (lex "nurse")
   (animate yes)
   (number plural)
   (qualifier ((cat clause)
               (mood relative)
               (scope {^ partic possessor})
               (tense past)
               (proc ((type composite) (relation-type possessive) (lex "send")))
               (partic ((agent ((cat proper)
                                (animate yes)
                                (gender masculine)
                                (lex "Peter")))
                        (affected {^ possessor})
                        (possessor ((cat partitive)
                                    (part ((cat common)
                                           (definite no)
                                           (cardinal ((value 2)))))
                                    (part-of ((cat common)
                                              (lex "nurse")
                                              (number plural)
                                              (animate yes)))))
                        (possessed ((cat common) (lex "letter")))))
               (dative-move no)))))

(def-test relative-other-two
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
                                   (status "other")
                                   (cardinal ((value 2)))))))))))

(def-test relative-describer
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
                        (affected ((cat common) (lex "letter") (describer ((lex "old")))))))))))

(def-test relative-two-of-whose
  "The man two of whose letters Ruth opened."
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
                        (affected ((cat partitive)
                                   (part ((cat common)
                                          (definite no)
                                          (cardinal ((value 2)))))
                                   (part-of ((cat common) (lex "letter") (number plural)))))))))))

(def-test relative-some-of-whose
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

(def-test relative-all-of-whose
  "The man all of whose letters Ruth opened."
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
                                   (total +)))))))))

(def-test relative-one-of-whom
  "The nurses, one of whom opened the letter."
  ((cat common)
   (lex "nurse")
   (animate yes)
   (number plural)
   (qualifier ((cat clause)
               (mood relative)
               (restrictive no)
               (scope {^ partic agent})
               (tense past)
               (proc ((type material) (lex "open")))
               (partic ((agent ((cat partitive)
                                (part ((cat common) (definite no) (cardinal ((value 1)))))
                                (part-of ((cat relative-pronoun) (number plural)))))
                        (affected ((cat common) (lex "letter")))))))))

(def-test relative-two-of-which
  "The letters two of which are open."
  ((cat common)
   (lex "letter")
   (number plural)
   (qualifier ((cat clause)
               (mood relative)
               (scope {^ partic carrier})
               (tense present)
               (proc ((type ascriptive)))
               (partic ((carrier ((cat partitive)
                                  (part ((cat common)
                                         (definite no)
                                         (cardinal ((value 2)))))
                                  (part-of ((cat relative-pronoun) (number plural)))))
                        (attribute ((cat ap) (lex "open")))))))))

(def-test relative-only-one-of-which
  "The letters, only one of which is open."
  ((cat common)
   (lex "letter")
   (number plural)
   (qualifier ((cat clause)
               (mood relative)
               (restrictive no)
               (scope {^ partic carrier})
               (tense present)
               (proc ((type ascriptive)))
               (partic ((carrier ((cat partitive)
                                  (part ((cat common)
                                         (definite no)
                                         (cardinal ((value 1)))))
                                  (part-of ((cat relative-pronoun) (number plural)))
                                  (adverb ((lex "only")))))
                        (attribute ((cat ap) (lex "open")))))))))

(def-test relative-half-of-which
  "The letters, half of which are open."
  ((cat common)
   (lex "letter")
   (number plural)
   (qualifier ((cat clause)
               (mood relative)
               (restrictive no)
               (scope {^ partic carrier})
               (tense present)
               (proc ((type ascriptive)))
               (partic ((carrier ((cat partitive)
                                  (part ((cat fraction) (num 1) (den 2) (digit no)))
                                  (part-of ((cat relative-pronoun)))))
                        (attribute ((cat ap) (lex "open")))))))))

(def-test relative-half-of-which-mass
  "Butter, half of which is open."
  ((cat common)
   (lex "butter")
   (countable no)
   (qualifier ((cat clause)
               (mood relative)
               (restrictive no)
               (scope {^ partic carrier})
               (tense present)
               (proc ((type ascriptive)))
               (partic ((carrier ((cat partitive)
                                  (part ((cat fraction) (num 1) (den 2) (digit no)))
                                  (part-of ((cat relative-pronoun)))))
                        (attribute ((cat ap) (lex "open")))))))))

(def-test relative-to-two-of-whom
  "The nurses, to two of whom Peter gave the letter."
  ((cat common)
   (lex "nurse")
   (animate yes)
   (number plural)
   (qualifier ((cat clause)
               (mood relative)
               (restrictive no)
               (scope {^ partic possessor})
               (tense past)
               (dative-move no)
               (proc ((type composite) (relation-type possessive) (lex "give")))
               (partic ((agent ((cat proper)
                                (animate yes)
                                (gender masculine)
                                (lex "Peter")))
                        (affected {^ possessor})
                        (possessed ((cat common) (lex "letter")))
                        (possessor ((cat partitive)
                                    (part ((cat common)
                                           (definite no)
                                           (cardinal ((value 2)))))
                                    (part-of ((cat relative-pronoun) (number plural)))))))))))

(def-test relative-by-one-of-whom
  "The nurses, by one of whom the letter was opened."
  ((cat common)
   (lex "nurse")
   (animate yes)
   (number plural)
   (qualifier ((cat clause)
               (mood relative)
               (restrictive no)
               (scope {^ partic agent})
               (tense past)
               (focus {^ partic affected})
               (proc ((type material) (lex "open")))
               (partic ((agent ((cat partitive)
                                (part ((cat common) (definite no) (cardinal ((value 1)))))
                                (part-of ((cat relative-pronoun) (number plural)))))
                        (affected ((cat common) (lex "letter")))))))))

(def-test relative-in-one-of-which
  "The gardens, in one of which Ruth slept."
  ((cat common)
   (lex "garden")
   (number plural)
   (qualifier ((cat clause)
               (mood relative)
               (restrictive no)
               (scope {^ circum location})
               (tense past)
               (proc ((type material) (effective no) (lex "sleep")))
               (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
               (circum ((location ((cat pp)
                                   (prep ((lex "in")))
                                   (np ((cat partitive)
                                        (part ((cat common)
                                               (definite no)
                                               (cardinal ((value 1)))))
                                        (part-of ((cat relative-pronoun) (number plural)))))))))))))

(def-test relative-author-of-which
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

(def-test relative-in-garden-of-which
  "The house, in the garden of which Ruth slept."
  ((cat common)
   (lex "house")
   (qualifier ((cat clause)
               (mood relative)
               (restrictive no)
               (scope {^ circum location})
               (tense past)
               (proc ((type material) (effective no) (lex "sleep")))
               (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
               (circum ((location ((cat pp)
                                   (prep ((lex "in")))
                                   (np ((cat common)
                                        (lex "garden")
                                        (qualifier ((cat pp)
                                                    (prep ((lex "of")))
                                                    (np ((cat relative-pronoun)))))))))))))))

(def-test relative-likes-of-which
  "An experience the likes of which you've never seen."
  ((cat common)
   (lex "experience")
   (definite no)
   (qualifier ((cat clause)
               (mood relative)
               (scope {^ partic phenomenon})
               (tense present-perfect)
               (proc ((type mental) (lex "see")))
               (adverb ((lex "never")))
               (partic ((processor ((cat personal-pronoun) (person second)))
                        (phenomenon ((cat common)
                                     (lex "like")
                                     (number plural)
                                     (qualifier ((np ((cat relative-pronoun)))))))))))))

(def-test relative-whose-mother
  "The man whose mother opened the letter."
  ((cat common)
   (lex "man")
   (animate yes)
   (qualifier ((cat clause)
               (mood relative)
               (scope {^ partic agent})
               (tense past)
               (proc ((type material) (lex "open")))
               (partic ((agent ((cat common)
                                (lex "mother")
                                (possessor ((cat relative-pronoun)))
                                (animate yes)))
                        (affected ((cat common) (lex "letter")))))))))

(def-test relative-to-whose-mother
  "The man, to whose mother Peter gave the letter."
  ((cat common)
   (lex "man")
   (animate yes)
   (qualifier ((cat clause)
               (mood relative)
               (restrictive no)
               (scope {^ partic possessor})
               (tense past)
               (proc ((type composite) (relation-type possessive) (lex "give")))
               (partic ((agent ((cat proper)
                                (animate yes)
                                (gender masculine)
                                (lex "Peter")))
                        (affected {^ possessor})
                        (possessed ((cat common) (lex "letter")))
                        (possessor ((cat common)
                                    (lex "mother")
                                    (possessor ((cat relative-pronoun)))
                                    (animate yes)))))))))

(def-test relative-two-of-which-long-distance
  "The letters two of which Ruth thinks Peter opened."
  ((cat common)
   (lex "letter")
   (number plural)
   (qualifier ((cat clause)
               (mood relative)
               (scope {^ partic phenomenon partic affected})
               (tense present)
               (proc ((type mental) (lex "think") (object-clause that) (transitive yes)))
               (partic ((processor ((cat proper)
                                    (animate yes)
                                    (gender feminine)
                                    (lex "Ruth")))
                        (phenomenon ((cat clause)
                                     (mood bound-nominal)
                                     (binder ((lex "")))
                                     (tense past)
                                     (proc ((type material) (lex "open")))
                                     (partic ((agent ((cat proper)
                                                      (animate yes)
                                                      (gender masculine)
                                                      (lex "Peter")))
                                              (affected ((cat partitive)
                                                         (part ((cat common)
                                                                (definite no)
                                                                (cardinal ((value 2)))))
                                                         (part-of ((cat relative-pronoun)
                                                                   (number plural)))))))))))))))

;; ============================================================
;; ONE OF THEM, NONE OF MY LETTERS, MINE
;; ============================================================
;; The whole in a partitive can be a pronoun or a name.  With (partitive yes) no is none of, and some, any,
;; either and neither have of too.  (number singular) measures one thing: most of the letter.  Without a
;; noun no is none and my is mine.
;; code/np.lisp (partitive), code/determiner.lisp (pre-det, possessive-without-noun).

(def-test one-of-them
  "One of them is open."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat partitive)
                      (part ((cat common) (definite no) (cardinal ((value 1)))))
                      (part-of ((cat personal-pronoun) (number plural)))))
            (attribute ((cat ap) (lex "open")))))))

(def-test two-of-us
  "Two of us are tired."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat partitive)
                      (part ((cat common) (definite no) (cardinal ((value 2)))))
                      (part-of ((cat personal-pronoun) (person first) (number plural)))))
            (attribute ((cat ap) (lex "tired")))))))

(def-test each-of-us
  "Each of us is tired."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat partitive)
                      (part ((cat common) (total +) (number singular)))
                      (part-of ((cat personal-pronoun) (person first) (number plural)))))
            (attribute ((cat ap) (lex "tired")))))))

(def-test none-of-them-part
  "None of them is open."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat partitive)
                      (part ((cat common) (total -)))
                      (part-of ((cat personal-pronoun) (number plural)))))
            (attribute ((cat ap) (lex "open")))))))

(def-test neither-of-them-part
  "Neither of them is open."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat partitive)
                      (part ((cat common) (total -) (reference-number dual)))
                      (part-of ((cat personal-pronoun) (number plural)))))
            (attribute ((cat ap) (lex "open")))))))

(def-test half-of-it
  "Half of it is open."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat partitive)
                      (part ((cat fraction) (num 1) (den 2) (digit no)))
                      (part-of ((cat personal-pronoun) (gender neuter)))))
            (attribute ((cat ap) (lex "open")))))))

(def-test rest-of-us
  "The rest of us are tired."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat partitive)
                      (part ((cat common) (lex "rest")))
                      (part-of ((cat personal-pronoun) (person first) (number plural)))
                      (number plural)))
            (attribute ((cat ap) (lex "tired")))))))

(def-test oldest-of-them
  "The oldest of them."
  ((cat partitive)
   (part ((cat common) (describer ((cat ap) (superlative yes) (lex "old")))))
   (part-of ((cat personal-pronoun) (number plural)))))

(def-test two-of-those
  "Two of those are open."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat partitive)
                      (part ((cat common) (definite no) (cardinal ((value 2)))))
                      (part-of ((cat demonstrative-pronoun)
                                (distance far)
                                (number plural)))))
            (attribute ((cat ap) (lex "open")))))))

(def-test some-of-this
  "Some of this is open."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat partitive)
                      (part ((cat common) (definite no) (selective yes) (countable no)))
                      (part-of ((cat demonstrative-pronoun) (distance near)))))
            (attribute ((cat ap) (lex "open")))))))

(def-test half-of-paris
  "Half of Paris is open."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat partitive)
                      (part ((cat fraction) (num 1) (den 2) (digit no)))
                      (part-of ((cat proper) (lex "Paris")))))
            (attribute ((cat ap) (lex "open")))))))

(def-test one-of-ruth-and-peter
  "One of Ruth and Peter."
  ((cat partitive)
   (part ((cat common) (definite no) (cardinal ((value 1)))))
   (part-of ((cat proper)
             (complex conjunction)
             (distinct ~(((cat proper) (animate yes) (gender feminine) (lex "Ruth"))
                         ((cat proper) (animate yes) (gender masculine) (lex "Peter"))))))))

(def-test one-of-them-object
  "One of us opened two of them."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat partitive)
                    (part ((cat common) (definite no) (cardinal ((value 1)))))
                    (part-of ((cat personal-pronoun) (person first) (number plural)))))
            (affected ((cat partitive)
                       (part ((cat common) (definite no) (cardinal ((value 2)))))
                       (part-of ((cat personal-pronoun) (number plural)))))))))

(def-test one-of-them-passive
  "Two of them were opened by one of us."
  ((cat clause)
   (tense past)
   (focus {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat partitive)
                    (part ((cat common) (definite no) (cardinal ((value 1)))))
                    (part-of ((cat personal-pronoun) (person first) (number plural)))))
            (affected ((cat partitive)
                       (part ((cat common) (definite no) (cardinal ((value 2)))))
                       (part-of ((cat personal-pronoun) (number plural)))))))))

(def-test one-of-them-recipient
  "Ruth gave the letter to one of us."
  ((cat clause)
   (tense past)
   (dative-move no)
   (proc ((type composite) (relation-type possessive) (lex "give")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected {^ possessor})
            (possessed ((cat common) (lex "letter")))
            (possessor ((cat partitive)
                        (part ((cat common) (definite no) (cardinal ((value 1)))))
                        (part-of ((cat personal-pronoun) (person first) (number plural)))))))))

(def-test one-of-them-yes-no
  "Did one of them open it?"
  ((cat clause)
   (mood yes-no)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat partitive)
                    (part ((cat common) (definite no) (cardinal ((value 1)))))
                    (part-of ((cat personal-pronoun) (number plural)))))
            (affected ((cat personal-pronoun) (gender neuter)))))))

(def-test one-of-them-who
  "Who opened the letter?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic agent})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat partitive)
                    (part ((cat common) (definite no) (cardinal ((value 1)))))
                    (part-of ((cat personal-pronoun) (number plural)))
                    (animate yes)))
            (affected ((cat common) (lex "letter")))))))

(def-test all-of-the-letters-part
  "All of them are open."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat partitive)
                      (part ((cat common) (total +) (number plural)))
                      (part-of ((cat personal-pronoun) (number plural)))))
            (attribute ((cat ap) (lex "open")))))))

(def-test not-one-of-them
  "Not one of them."
  ((cat partitive)
   (part ((cat common) (definite no) (cardinal ((value 1)))))
   (part-of ((cat personal-pronoun) (number plural)))
   (adverb ((lex "not")))))

(def-test almost-none-of-them
  "Almost none of them."
  ((cat partitive)
   (part ((cat common) (total -)))
   (part-of ((cat personal-pronoun) (number plural)))
   (adverb ((lex "almost")))))

(def-test only-two-of-the-letters
  "Only two of the letters are open."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat partitive)
                      (part ((cat common) (definite no) (cardinal ((value 2)))))
                      (part-of ((cat common) (lex "letter") (number plural)))
                      (adverb ((lex "only")))))
            (attribute ((cat ap) (lex "open")))))))

(def-test none-of-the-letters
  "None of the letters are open."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common) (lex "letter") (partitive yes) (total -)))
            (attribute ((cat ap) (lex "open")))))))

(def-test none-of-my-letters
  "None of my letters."
  ((cat common)
   (lex "letter")
   (partitive yes)
   (total -)
   (possessor ((cat personal-pronoun) (person first)))))

(def-test none-of-them
  "None of them are open."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat personal-pronoun) (number plural) (partitive yes) (total -)))
            (attribute ((cat ap) (lex "open")))))))

(def-test none-of-it
  "None of it is open."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat personal-pronoun) (partitive yes) (total -)))
            (attribute ((cat ap) (lex "open")))))))

(def-test neither-of-my-letters
  "Neither of my letters."
  ((cat common)
   (lex "letter")
   (partitive yes)
   (total -)
   (reference-number dual)
   (possessor ((cat personal-pronoun) (person first)))))

(def-test neither-of-the-two-letters
  "Neither of the two letters."
  ((cat common)
   (lex "letter")
   (partitive yes)
   (total -)
   (reference-number dual)
   (cardinal ((value 2)))))

(def-test both-of-them
  "Both of them are open."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat personal-pronoun) (number dual) (partitive yes) (total +)))
            (attribute ((cat ap) (lex "open")))))))

(def-test some-of-the-letters
  "Some of the letters."
  ((cat common) (lex "letter") (partitive yes) (selective yes)))

(def-test some-of-them
  "Some of them are open."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat personal-pronoun)
                      (number plural)
                      (partitive yes)
                      (selective yes)))
            (attribute ((cat ap) (lex "open")))))))

(def-test any-of-them
  "Ruth didn't open any of them."
  ((cat clause)
   (tense past)
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat personal-pronoun)
                       (number plural)
                       (partitive yes)
                       (selective yes)
                       (reference-polarity -)))))))

(def-test either-of-the-letters
  "Either of the letters."
  ((cat common) (lex "letter") (partitive yes) (selective yes) (reference-number dual)))

(def-test most-of-the-letter
  "Most of the letter is open."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common)
                      (lex "letter")
                      (partitive yes)
                      (number singular)
                      (superlative yes)
                      (orientation +)))
            (attribute ((cat ap) (lex "open")))))))

(def-test all-of-my-letter
  "All of my letter."
  ((cat common)
   (lex "letter")
   (partitive yes)
   (number singular)
   (total +)
   (possessor ((cat personal-pronoun) (person first)))))

(def-test most-of-paris
  "Most of Paris."
  ((cat proper) (lex "Paris") (partitive yes) (superlative yes) (orientation +)))

(def-test none-of-the-smiths
  "None of the Smiths."
  ((cat proper) (lex "Smith") (number plural) (partitive yes) (total -)))

(def-test two-of-them-refused
  "<fail>"
  ((cat personal-pronoun) (partitive yes) (number plural) (cardinal ((value 2)))))

(def-test no-more-letters
  "No more letters."
  ((cat common)
   (lex "letter")
   (total -)
   (comparative yes)
   (orientation +)
   (number plural)))

(def-test no-more-butter
  "No more butter."
  ((cat common) (lex "butter") (countable no) (total -) (comparative yes) (orientation +)))

(def-test no-few-letters
  "<fail>"
  ((cat common) (lex "letter") (number plural) (total -) (orientation -)))

(def-test all-enough-letters
  "<fail>"
  ((cat common)
   (lex "letter")
   (number plural)
   (total +)
   (evaluative yes)
   (evaluation +)
   (orientation +)))

(def-test none
  "Ruth opened none."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (head ((gap yes))) (total -)))))))

(def-test mine
  "Hers opened mine."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common)
                    (head ((gap yes)))
                    (possessor ((cat personal-pronoun) (gender feminine) (animate yes)))
                    (animate yes)))
            (affected ((cat common)
                       (head ((gap yes)))
                       (possessor ((cat personal-pronoun) (person first)))))))))

(def-test mine-plural
  "Mine are open."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common)
                      (head ((gap yes)))
                      (possessor ((cat personal-pronoun) (person first)))
                      (number plural)))
            (attribute ((cat ap) (lex "open")))))))

(def-test mine-attribute
  "This letter is mine."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common) (lex "letter") (distance near)))
            (attribute ((cat common)
                        (head ((gap yes)))
                        (possessor ((cat personal-pronoun) (person first)))))))))

(def-test mine-yours
  "My letter and yours."
  ((cat common)
   (complex conjunction)
   (distinct ~(((cat common)
                (lex "letter")
                (possessor ((cat personal-pronoun) (person first))))
               ((cat common)
                (head ((gap yes)))
                (possessor ((cat personal-pronoun) (person second))))))))

(def-test mine-letter-of
  "This letter of mine."
  ((cat common)
   (lex "letter")
   (distance near)
   (qualifier ((np ((cat common)
                    (head ((gap yes)))
                    (possessor ((cat personal-pronoun) (person first)))))))))

(def-test mine-one-of
  "One of mine."
  ((cat partitive)
   (part ((cat common) (definite no) (cardinal ((value 1)))))
   (part-of ((cat common)
             (head ((gap yes)))
             (possessor ((cat personal-pronoun) (person first)))
             (number plural)))))

;; ============================================================
;; CLAUSES AS SUBJECTS, OBJECTS AND COMPLEMENTS
;; ============================================================
;; Without a mood, and with nothing in the process about it (subject-clause, object-clause), a
;; clause with a subject of its own or a tense takes that, and the others are infinitives:
;; open-mood in code/clause.lisp.  A conjunction takes its mood from the first conjunct:
;; conjunction-mood in code/complex.lisp.

(def-test object-that
  "Peter believes that Ruth sleeps."
  ((cat clause)
   (proc ((type mental) (lex "believe")))
   (partic ((processor ((cat proper) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (proc ((type material) (effective no) (lex "sleep")))
                         (partic ((agent ((cat proper) (gender feminine) (lex "Ruth")))))))))))

(def-test object-that-past
  "Peter believes that Ruth won."
  ((cat clause)
   (proc ((type mental) (lex "believe")))
   (partic ((processor ((cat proper) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (proc ((type material) (effective no) (lex "win")))
                         (partic ((agent ((cat proper) (gender feminine) (lex "Ruth")))))))))))

(def-test object-that-pronoun
  "Peter believes that he won."
  ((cat clause)
   (proc ((type mental) (lex "believe")))
   (partic ((processor ((cat proper)
                        (gender masculine)
                        (lex "Peter")
                        (index ((gender masculine)))))
            (phenomenon ((cat clause)
                         (tense past)
                         (proc ((type material) (effective no) (lex "win")))
                         (partic ((agent ((cat personal-pronoun)
                                          (index {^4 processor index})))))))))))

(def-test object-that-rain
  "Peter believes that it rains."
  ((cat clause)
   (proc ((type mental) (lex "believe")))
   (partic ((processor ((cat proper) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause) (proc ((type natural-phenom) (lex "rain")))))))))

(def-test object-that-addressee
  "Peter told Ruth that the letter was open."
  ((cat clause)
   (tense past)
   (proc ((type verbal) (lex "tell")))
   (partic ((sayer ((cat proper) (gender masculine) (lex "Peter")))
            (addressee ((cat proper) (gender feminine) (lex "Ruth")))
            (verbalization ((cat clause)
                            (tense past)
                            (proc ((type ascriptive)))
                            (partic ((carrier ((cat common) (lex "letter")))
                                     (attribute ((cat ap) (lex "open")))))))))))

(def-test object-that-lexical
  "Ruth knew that Peter won."
  ((cat clause)
   (tense past)
   (proc ((type lexical)
          (lex "know")
          (subcat ((1 {^3 lex-roles knower}) (2 {^3 lex-roles known})))))
   (lex-roles ((knower ((cat proper) (lex "Ruth")))
               (known ((cat clause)
                       (tense past)
                       (proc ((type material) (effective no) (lex "win")))
                       (partic ((agent ((cat proper) (lex "Peter")))))))))))

(def-test object-that-yes-no
  "Does Peter believe that Ruth won?"
  ((cat clause)
   (mood yes-no)
   (proc ((type mental) (lex "believe")))
   (partic ((processor ((cat proper) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (proc ((type material) (effective no) (lex "win")))
                         (partic ((agent ((cat proper) (gender feminine) (lex "Ruth")))))))))))

(def-test object-that-question
  "What does Peter believe Ruth opened?"
  ((cat clause)
   (mood wh)
   (scope {^ partic phenomenon partic affected})
   (proc ((type mental) (lex "believe")))
   (partic ((processor ((cat proper) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper) (gender feminine) (lex "Ruth")))
                                  (affected ((animate no)))))))))))

(def-test object-that-passive
  "That Ruth won is believed by Peter."
  ((cat clause)
   (proc ((type mental) (voice passive) (lex "believe")))
   (partic ((processor ((cat proper) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (proc ((type material) (effective no) (lex "win")))
                         (partic ((agent ((cat proper) (gender feminine) (lex "Ruth")))))))))))

(def-test object-to
  "Peter tried to open the letter."
  ((cat clause)
   (tense past)
   (proc ((type mental) (lex "try")))
   (partic ((processor ((cat proper) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (controlled {^ partic agent})
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((index {^4 processor index})))
                                  (affected ((cat common) (lex "letter")))))))))))

(def-test object-to-index
  "Peter tried to open the letter."
  ((cat clause)
   (tense past)
   (proc ((type mental) (lex "try")))
   (partic ((processor ((cat proper) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((index {^4 processor index})))
                                  (affected ((cat common) (lex "letter")))))))))))

(def-test object-ing
  "Peter likes opening letters."
  ((cat clause)
   (proc ((type mental) (lex "like")))
   (partic ((processor ((cat proper) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood present-participle)
                         (controlled {^ partic agent})
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((index {^4 processor index})))
                                  (affected ((cat common)
                                             (definite no)
                                             (number plural)
                                             (lex "letter")))))))))))

(def-test subject-that
  "That Ruth won surprised Peter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "surprise")))
   (partic ((agent ((cat clause)
                    (tense past)
                    (proc ((type material) (effective no) (lex "win")))
                    (partic ((agent ((cat proper) (gender feminine) (lex "Ruth")))))))
            (affected ((cat proper) (gender masculine) (lex "Peter")))))))

(def-test subject-that-be
  "That Ruth opened the letter was a mistake."
  ((cat clause)
   (tense past)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat clause)
                      (tense past)
                      (proc ((type material) (lex "open")))
                      (partic ((agent ((cat proper) (lex "Ruth")))
                               (affected ((cat common) (lex "letter")))))))
            (attribute ((cat common) (definite no) (lex "mistake")))))))

(def-test subject-to-be
  "To open the letter was a mistake."
  ((cat clause)
   (tense past)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat clause)
                      (proc ((type material) (lex "open")))
                      (partic ((affected ((cat common) (lex "letter")))))))
            (attribute ((cat common) (definite no) (lex "mistake")))))))

(def-test complement-that
  "The problem is that Ruth won."
  ((cat clause)
   (proc ((type ascriptive) (mode equative)))
   (partic ((identifier ((cat clause)
                         (tense past)
                         (proc ((type material) (effective no) (lex "win")))
                         (partic ((agent ((cat proper) (lex "Ruth")))))))
            (identified ((cat common) (lex "problem")))))))

(def-test complement-to
  "The plan is to open the letter."
  ((cat clause)
   (proc ((type ascriptive) (mode equative)))
   (partic ((identifier ((cat clause)
                         (proc ((type material) (lex "open")))
                         (partic ((affected ((cat common) (lex "letter")))))))
            (identified ((cat common) (lex "plan")))))))

(def-test conjoined-that-that
  "Peter knew that Ruth opened the letter and that Bo read it."
  ((cat clause)
   (tense past)
   (proc ((type mental) (lex "know") (object-clause that)))
   (partic ((processor ((cat proper) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (complex conjunction)
                         (distinct ~(((cat clause)
                                      (mood bound-nominal)
                                      (tense past)
                                      (proc ((type material) (lex "open")))
                                      (partic ((agent ((cat proper)
                                                       (gender feminine)
                                                       (lex "Ruth")))
                                               (affected ((cat common) (lex "letter"))))))
                                     ((cat clause)
                                      (mood bound-nominal)
                                      (tense past)
                                      (proc ((type material) (lex "read")))
                                      (partic ((agent ((cat proper)
                                                       (gender masculine)
                                                       (lex "Bo")))
                                               (affected ((cat personal-pronoun)
                                                          (gender neuter))))))))))))))

(def-test conjoined-that
  "Peter knew that Ruth opened the letter and Bo read it."
  ((cat clause)
   (tense past)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (complex conjunction)
                         (distinct ~(((cat clause)
                                      (tense past)
                                      (proc ((type material) (lex "open")))
                                      (partic ((agent ((cat proper)
                                                       (gender feminine)
                                                       (lex "Ruth")))
                                               (affected ((cat common) (lex "letter"))))))
                                     ((cat clause)
                                      (tense past)
                                      (proc ((type material) (lex "read")))
                                      (partic ((agent ((cat proper)
                                                       (gender masculine)
                                                       (lex "Bo")))
                                               (affected ((cat personal-pronoun)
                                                          (gender neuter))))))))))))))

(def-test conjoined-that-three
  "Peter knew that Ruth opened the letter, that Bo read it and that Ruth closed the door."
  ((cat clause)
   (tense past)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (complex conjunction)
                         (distinct ~(((cat clause)
                                      (mood bound-nominal)
                                      (tense past)
                                      (proc ((type material) (lex "open")))
                                      (partic ((agent ((cat proper)
                                                       (gender feminine)
                                                       (lex "Ruth")))
                                               (affected ((cat common) (lex "letter"))))))
                                     ((cat clause)
                                      (mood bound-nominal)
                                      (tense past)
                                      (proc ((type material) (lex "read")))
                                      (partic ((agent ((cat proper)
                                                       (gender masculine)
                                                       (lex "Bo")))
                                               (affected ((cat personal-pronoun)
                                                          (gender neuter))))))
                                     ((cat clause)
                                      (mood bound-nominal)
                                      (tense past)
                                      (proc ((type material) (lex "close")))
                                      (partic ((agent ((cat proper)
                                                       (gender feminine)
                                                       (lex "Ruth")))
                                               (affected ((cat common) (lex "door"))))))))))))))

(def-test conjoined-to
  "Peter tried to open the letter and to read it."
  ((cat clause)
   (tense past)
   (proc ((type mental) (lex "try")))
   (partic ((processor ((cat proper) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (complex conjunction)
                         (distinct ~(((cat clause)
                                      (mood to-infinitive)
                                      (controlled {^ partic agent})
                                      (proc ((type material) (lex "open")))
                                      (partic ((agent ((index {^7 processor index})))
                                               (affected ((cat common) (lex "letter"))))))
                                     ((cat clause)
                                      (mood to-infinitive)
                                      (controlled {^ partic agent})
                                      (proc ((type material) (lex "read")))
                                      (partic ((agent ((index {^8 processor index})))
                                               (affected ((cat personal-pronoun)
                                                          (gender neuter))))))))))))))

(def-test conjoined-to-once
  "Peter tried to open the letter and to read it."
  ((cat clause)
   (tense past)
   (proc ((type mental) (lex "try")))
   (partic ((processor ((cat proper) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (complex conjunction)
                         (mood to-infinitive)
                         (distinct ~(((cat clause)
                                      (controlled {^ partic agent})
                                      (proc ((type material) (lex "open")))
                                      (partic ((agent ((index {^7 processor index})))
                                               (affected ((cat common) (lex "letter"))))))
                                     ((cat clause)
                                      (controlled {^ partic agent})
                                      (proc ((type material) (lex "read")))
                                      (partic ((agent ((index {^8 processor index})))
                                               (affected ((cat personal-pronoun)
                                                          (gender neuter))))))))))))))

;; ============================================================
;; ADJECTIVE, ADVERB AND PREPOSITIONAL PHRASES
;; ============================================================
;; Adjectives and adverbs share degree-phrase in code/gr-modular.lisp: modifier and
;; qualifier of any category, post-modifier, comparative, superlative.
;; -er or more, by the form of the word: INFLECTED-DEGREE-P in src/linearize3.lisp;
;; (inflected yes) or (inflected no) overrides it.
;; The object of a preposition can be a clause, an adverb or a prepositional phrase.

(def-test ap-enough
  "Ruth is old enough to open the letter."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (lex "Ruth")))
            (attribute ((cat ap)
                        (lex "old")
                        (post-modifier ((lex "enough")))
                        (qualifier ((cat clause)
                                    (mood to-infinitive)
                                    (proc ((type material) (lex "open")))
                                    (partic ((affected ((cat common) (lex "letter")))))))))))))

(def-test ap-qualifier-measure
  "The letter is worth ten dollars."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common) (lex "letter")))
            (attribute ((cat ap)
                        (lex "worth")
                        (qualifier ((cat measure)
                                    (quantity ((value 10)))
                                    (unit ((lex "dollar")))))))))))

(def-test ap-qualifier-pronoun
  "The letter is worth it."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common) (lex "letter")))
            (attribute ((cat ap) (lex "worth") (qualifier ((cat pronoun)))))))))

(def-test ap-qualifier-adverb
  "The house is available here."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common) (lex "house")))
            (attribute ((cat ap) (lex "available") (qualifier ((cat adv) (lex "here")))))))))

(def-test ap-qualifier-question
  "Ruth is sure who opened the letter."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (lex "Ruth")))
            (attribute ((cat ap)
                        (lex "sure")
                        (qualifier ((cat clause)
                                    (mood wh-nominal)
                                    (scope {^ partic agent})
                                    (tense past)
                                    (proc ((type material) (lex "open")))
                                    (partic ((agent ((animate yes)))
                                             (affected ((cat common) (lex "letter")))))))))))))

(def-test ap-qualifier-for-to
  "It's easy for Peter to open the letter."
  ((cat clause)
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

(def-test ap-measure
  "Ruth is three years old."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat ap)
                        (lex "old")
                        (modifier ((cat measure)
                                   (quantity ((value 3)))
                                   (unit ((lex "year")))))))))))

(def-test ap-measure-describer
  "A three year old boy."
  ((cat common)
   (definite no)
   (lex "boy")
   (describer ((cat ap)
               (lex "old")
               (modifier ((cat measure) (quantity ((value 3))) (unit ((lex "year")))))))))

(def-test ap-modifier-adverb
  "A very long letter."
  ((cat common)
   (definite no)
   (lex "letter")
   (describer ((cat ap) (lex "long") (modifier ((cat adv) (lex "very")))))))

(def-test ap-modifier-modified
  "Ruth isn't very old."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (lex "Ruth")))
            (attribute ((cat ap)
                        (lex "old")
                        (modifier ((cat adv)
                                   (lex "very")
                                   (modifier ((cat adv) (lex "not")))))))))))

(def-test ap-superlative-most
  "The most beautiful garden."
  ((cat common) (lex "garden") (describer ((cat ap) (lex "beautiful") (superlative yes)))))

(def-test advp-more
  "Ruth ran more slowly than Peter."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "run")))
   (partic ((agent ((cat proper) (lex "Ruth")))))
   (circum ((manner ((cat adv)
                     (lex "slowly")
                     (comparative yes)
                     (comparison ((np ((cat proper) (lex "Peter")))))))))))

(def-test advp-comparative-modifier
  "Ruth ran much faster than Peter."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "run")))
   (partic ((agent ((cat proper) (lex "Ruth")))))
   (circum ((manner ((cat adv)
                     (lex "fast")
                     (comparative yes)
                     (modifier ((lex "much")))
                     (comparison ((np ((cat proper) (lex "Peter")))))))))))

(def-test advp-as
  "Ruth ran as fast as Peter."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "run")))
   (partic ((agent ((cat proper) (lex "Ruth")))))
   (circum ((manner ((cat adv)
                     (lex "fast")
                     (comparative yes)
                     (polarity equal)
                     (comparison ((np ((cat proper) (lex "Peter")))))))))))

(def-test advp-superlative
  "Ruth ran fastest."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "run")))
   (partic ((agent ((cat proper) (lex "Ruth")))))
   (circum ((manner ((cat adv) (lex "fast") (superlative yes)))))))

(def-test advp-enough
  "Ruth ran fast enough."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "run")))
   (partic ((agent ((cat proper) (lex "Ruth")))))
   (circum ((manner ((cat adv) (lex "fast") (post-modifier ((lex "enough")))))))))

(def-test pp-clause
  "Ruth left without opening the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "leave")))
   (partic ((agent ((cat proper) (lex "Ruth")))))
   (circum ((manner ((cat pp)
                     (prep ((lex "without")))
                     (np ((cat clause)
                          (proc ((type material) (lex "open")))
                          (partic ((affected ((cat common) (lex "letter")))))))))))))

(def-test pp-adverb
  "Until recently."
  ((cat pp) (prep ((lex "until"))) (np ((cat adv) (lex "recently")))))

(def-test pp-pp
  "From under the table."
  ((cat pp)
   (prep ((lex "from")))
   (np ((cat pp) (prep ((lex "under"))) (np ((cat common) (lex "table")))))))

(def-test pp-measure
  "Three days after the game."
  ((cat pp)
   (prep ((lex "after")
          (adverb ((cat measure) (quantity ((value 3))) (unit ((lex "day")))))))
   (np ((cat common) (lex "game")))))

(def-test pp-modifier
  "Soon after the game."
  ((cat pp)
   (prep ((lex "after") (adverb ((lex "soon")))))
   (np ((cat common) (lex "game")))))

(def-test advp-complement
  "The sun rises very soon after the sky turns."
  ((cat clause)
   (tense present)
   (proc ((type material) (agentive no) (lex "rise")))
   (partic ((affected ((cat common) (lex "sun")))))
   (circum ((time ((cat adv-p)
                   (head ((lex "soon") (modifier ((lex "very")))))
                   (compl ((cat clause)
                           (mood bound)
                           (binder ((lex "after")))
                           (proc ((agentive no)
                                     (effective yes)
                                     (effect-type dispositive)
                                     (type material)
                                     (lex "turn")))
                           (partic ((affected ((cat common) (lex "sky")))))))))))))

;; ============================================================
;; NOUN PHRASES
;; ============================================================
;; Names can have a describer, classifier, qualifier, possessor, distance, status, ordinal and
;; cardinal, (definite no) and (determiner none).
;; A relative clause after a name is not restrictive, unless it has (restrictive yes).
;; adverb: before the determiner.
;; Qualifiers of any category; date, measure and partitive as possessors; date and
;; absolute-time as classifiers.

(def-test name-describer
  "The old Ruth."
  ((cat proper) (lex "Ruth") (describer ((lex "old")))))

(def-test name-describer-no-determiner
  "Old Ruth."
  ((cat proper) (lex "Ruth") (describer ((lex "old"))) (determiner none)))

(def-test name-classifier
  "Shannon Hotel."
  ((cat proper) (lex "Hotel") (classifier ((cat proper) (lex "Shannon")))))

(def-test name-full
  "The famous Shannon Hotel in Ireland."
  ((cat proper)
   (lex "Hotel")
   (describer ((lex "famous")))
   (classifier ((cat proper) (lex "Shannon")))
   (qualifier ((cat pp) (prep ((lex "in"))) (np ((cat proper) (lex "Ireland")))))))

(def-test name-relative
  "Ruth, who opened the letter, is tired."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper)
                      (lex "Ruth")
                      (qualifier ((cat clause)
                                  (mood relative)
                                  (scope {^ partic agent})
                                  (tense past)
                                  (proc ((type material) (lex "open")))
                                  (partic ((agent ((animate yes)))
                                           (affected ((cat common) (lex "letter")))))))))
            (attribute ((lex "tired")))))))

(def-test name-relative-restrictive
  "The Ruth who opened the letter is tired."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper)
                      (lex "Ruth")
                      (qualifier ((cat clause)
                                  (restrictive yes)
                                  (mood relative)
                                  (scope {^ partic agent})
                                  (tense past)
                                  (proc ((type material) (lex "open")))
                                  (partic ((agent ((animate yes)))
                                           (affected ((cat common) (lex "letter")))))))))
            (attribute ((lex "tired")))))))

(def-test name-possessor
  "My Ruth."
  ((cat proper) (lex "Ruth") (possessor ((cat personal-pronoun) (person first)))))

(def-test name-indefinite
  "A Ruth."
  ((cat proper) (lex "Ruth") (definite no)))

(def-test name-near
  "This Ruth."
  ((cat proper) (lex "Ruth") (distance near)))

(def-test name-plural
  "The Smiths."
  ((cat proper) (lex "Smith") (number plural)))

(def-test name-cardinal
  "The two Smiths."
  ((cat proper) (lex "Smith") (cardinal ((value 2)))))

(def-test name-ordinal
  "A second Ruth."
  ((cat proper) (lex "Ruth") (ordinal ((value 2))) (definite no)))

(def-test name-status
  "The same Ruth."
  ((cat proper) (lex "Ruth") (status "same")))

(def-test name-each
  "Each Monday."
  ((cat proper) (lex "Monday") (total +)))

(def-test name-title-qualifier
  "Dr. Smith of London."
  ((cat compound-proper)
   (head ((cat person-name) (title ((lex "Dr."))) (last-name ((lex "Smith")))))
   (qualifier ((cat pp) (prep ((lex "of"))) (np ((cat proper) (lex "London")))))))

(def-test np-adverb
  "Only Ruth opened almost all the letters."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (lex "Ruth") (adverb ((lex "only")))))
            (affected ((cat common)
                       (lex "letter")
                       (adverb ((lex "almost")))
                       (total +)
                       (number plural)))))))

(def-test np-adverb-common
  "Even the letter."
  ((cat common) (lex "letter") (adverb ((lex "even")))))

(def-test np-adverb-pronoun
  "Even I."
  ((cat personal-pronoun) (person first) (adverb ((lex "even")))))

(def-test np-qualifier-np
  "Five dollars a share."
  ((cat common)
   (lex "dollar")
   (cardinal ((value 5)))
   (definite no)
   (qualifier ((cat common) (definite no) (lex "share")))))

(def-test np-qualifier-adverb
  "The room upstairs."
  ((cat common) (lex "room") (qualifier ((cat adv) (lex "upstairs")))))

(def-test np-qualifier-ago
  "Six years ago."
  ((cat common)
   (lex "year")
   (cardinal ((value 6)))
   (definite no)
   (qualifier ((cat adv) (lex "ago")))))

(def-test np-qualifier-namely
  "The queen, namely Ruth."
  ((cat common)
   (lex "queen")
   (qualifier ((cat pp)
               (restrictive no)
               (prep ((lex "namely")))
               (np ((cat proper) (lex "Ruth")))))))

(def-test np-qualifier-brackets
  "The queen (in London)."
  ((cat common)
   (lex "queen")
   (qualifier ((cat pp)
               (restrictive no)
               (punctuation ((before "(") (after ")")))
               (prep ((lex "in")))
               (np ((cat proper) (lex "London")))))))

(def-test np-qualifier-participle
  "The idea of opening the letter."
  ((cat common)
   (lex "idea")
   (qualifier ((cat pp)
               (prep ((lex "of")))
               (np ((cat clause)
                    (mood present-participle)
                    (proc ((type material) (lex "open")))
                    (partic ((affected ((cat common) (lex "letter")))))))))))

(def-test np-qualifier-that
  "The fact that Ruth opened the letter."
  ((cat common)
   (lex "fact")
   (qualifier ((cat clause)
               (mood bound-nominal)
               (tense past)
               (proc ((type material) (lex "open")))
               (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
                        (affected ((cat common) (lex "letter")))))))))

(def-test np-qualifier-question
  "The question who opened the letter."
  ((cat common)
   (lex "question")
   (qualifier ((cat clause)
               (mood wh-nominal)
               (scope {^ partic agent})
               (tense past)
               (proc ((type material) (lex "open")))
               (partic ((agent ((animate yes))) (affected ((cat common) (lex "letter")))))))))

(def-test np-qualifier-when
  "Their luck when it comes to money."
  ((cat common)
   (lex "luck")
   (possessor ((cat personal-pronoun) (number plural)))
   (qualifier ((cat clause)
               (mood bound-adverbial)
               (binder ((lex "when")))
               (proc ((type material) (effective no) (lex "come")))
               (partic ((agent ((cat personal-pronoun)))))
               (pred-modif ((destination ((cat pp)
                                          (prep ((lex "to")))
                                          (np ((cat common)
                                               (countable no)
                                               (definite no)
                                               (lex "money")))))))))))

(def-test np-classifier-date
  "A Monday meeting."
  ((cat common)
   (definite no)
   (lex "meeting")
   (classifier ((cat date) (day-name ((lex "Monday")))))))

(def-test np-classifier-time
  "A 5 p.m. meeting."
  ((cat common)
   (definite no)
   (lex "meeting")
   (classifier ((cat absolute-time) (hour ((value 5))) (period pm)))))

(def-test np-range
  "10 to 15 letters."
  ((cat common)
   (definite no)
   (lex "letter")
   (cardinal ((complex conjunction)
              (conjunction ((lex "to")))
              (distinct ~(((cat cardinal) (value 10) (digit yes))
                          ((cat cardinal) (value 15))))))))

(def-test np-range-or
  "Two or three letters."
  ((cat common)
   (definite no)
   (lex "letter")
   (cardinal ((complex conjunction)
              (conjunction ((lex "or")))
              (distinct ~(((cat cardinal) (value 2)) ((cat cardinal) (value 3))))))))

(def-test np-range-measure
  "From 10 to 15 dollars."
  ((cat pp)
   (prep ((lex "from")))
   (np ((cat measure)
        (quantity ((complex conjunction)
                   (conjunction ((lex "to")))
                   (distinct ~(((cat cardinal) (value 10) (digit yes))
                               ((cat cardinal) (value 15))))))
        (unit ((lex "dollar")))))))

(def-test np-possessor-date
  "Monday's letter."
  ((cat common) (lex "letter") (possessor ((cat date) (day-name ((lex "Monday")))))))

(def-test np-possessor-measure
  "Three days' work."
  ((cat common)
   (lex "work")
   (possessor ((cat measure) (quantity ((value 3))) (unit ((lex "day")))))))

(def-test np-possessor-partitive
  "One of the nurses' car."
  ((cat common)
   (lex "car")
   (possessor ((cat partitive)
               (part ((cat cardinal) (value 1)))
               (part-of ((cat common) (number plural) (lex "nurse")))))))

(def-test partitive-percent-mass
  "23% of the sugar is sweet."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat partitive)
                      (part ((cat cardinal) (value 23) (percent yes)))
                      (part-of ((cat common) (countable no) (definite yes) (lex "sugar")))))
            (attribute ((lex "sweet")))))))

(def-test partitive-cup
  "A cup of tea is sweet."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat partitive)
                      (part ((cat common) (lex "cup") (definite no)))
                      (part-of ((cat common) (countable no) (definite no) (lex "tea")))))
            (attribute ((lex "sweet")))))))

;; ============================================================
;; QUANTIFIERS AND NUMBERS
;; ============================================================
;; With (partitive yes) these, my or Ruth's is kept after of.  A noun phrase that cannot say all that is given
;; does not unify.  code/determiner.lisp.

(def-test quantifier-most-of
  "Most of my letters."
  ((cat common)
   (lex "letter")
   (partitive yes)
   (number plural)
   (superlative yes)
   (orientation +)
   (possessor ((cat personal-pronoun) (person first)))))

(def-test quantifier-few-of
  "A few of these letters."
  ((cat common)
   (lex "letter")
   (partitive yes)
   (number plural)
   (orientation +)
   (degree -)
   (distance near)))

(def-test quantifier-some-of
  "Some of Ruth's butter."
  ((cat common)
   (lex "butter")
   (partitive yes)
   (countable no)
   (orientation +)
   (possessor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))

(def-test quantifier-enough-of
  "Enough of the letters."
  ((cat common)
   (lex "letter")
   (partitive yes)
   (number plural)
   (evaluative yes)
   (evaluation +)
   (orientation +)))

(def-test quantifier-more-of
  "More of these letters."
  ((cat common)
   (lex "letter")
   (partitive yes)
   (number plural)
   (comparative yes)
   (orientation +)
   (distance near)))

(def-test quantifier-all-of
  "All of these letters."
  ((cat common) (lex "letter") (partitive yes) (number plural) (total +) (distance near)))

(def-test quantifier-all-of-it
  "All of it."
  ((cat personal-pronoun) (partitive yes) (number singular) (total +)))

(def-test quantifier-little-of-it
  "Little of it."
  ((cat personal-pronoun)
   (partitive yes)
   (number singular)
   (countable no)
   (orientation -)))

(def-test quantifier-some-of-indefinite
  "Some of my letters."
  ((cat common)
   (lex "letter")
   (definite no)
   (partitive yes)
   (number plural)
   (orientation +)
   (possessor ((cat personal-pronoun) (person first)))))

(def-test quantifier-some-of-them
  "Some of them."
  ((cat personal-pronoun) (partitive yes) (number plural) (definite no) (orientation +)))

(def-test quantifier-few-of-them
  "Few of them."
  ((cat personal-pronoun) (partitive yes) (number plural) (orientation -)))

(def-test quantifier-small-number
  "A small number of letters."
  ((cat common)
   (lex "letter")
   (definite no)
   (partitive yes)
   (number plural)
   (orientation -)))

(def-test quantifier-small-amount
  ("A small amount of butter."
   "A small quantity of butter.")
  ((cat common)
   (lex "butter")
   (definite no)
   (partitive yes)
   (countable no)
   (orientation -)))

(def-test quantifier-few
  "Few letters."
  ((cat common) (lex "letter") (definite no) (orientation -)))

(def-test quantifier-some
  "Some letters."
  ((cat common) (lex "letter") (definite no) (orientation +)))

(def-test number-other
  "Two other letters."
  ((cat common) (lex "letter") (status "other") (cardinal ((value 2))) (definite no)))

(def-test other-number
  "The other two letters."
  ((cat common) (lex "letter") (status "other") (cardinal ((value 2)))))

(def-test quantifier-other
  "Few other letters."
  ((cat common) (lex "letter") (status "other") (orientation -) (definite no)))

(def-test determiner-indefinite-this
  "<fail>"
  ((cat common) (lex "letter") (definite no) (distance near)))

(def-test letter-of-mine
  "A letter of mine."
  ((cat common)
   (lex "letter")
   (definite no)
   (qualifier ((cat pp) (prep ((lex "of"))) (np ((cat trivial-proper) (lex "mine")))))))

(def-test determiner-each
  "Each letter."
  ((cat common) (lex "letter") (total +) (number singular)))

(def-test determiner-every
  "Every letter."
  ((cat common) (lex "letter") (total +) (number singular) (reference-type collective)))

(def-test determiner-almost-every
  "Almost every letter."
  ((cat common) (lex "letter") (total +) (number singular) (adverb ((lex "almost")))))

(def-test determiner-second-two
  "The second two letters."
  ((cat common) (lex "letter") (ordinal ((value 2))) (cardinal ((value 2)))))

(def-test means-two
  "Ruth came by the two trains."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "come")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (pred-modif ((means ((cat pp) (np ((cat common) (lex "train") (cardinal ((value 2)))))))))))

(def-test means-this
  "Ruth came by this train."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "come")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (pred-modif ((means ((cat pp) (np ((cat common) (lex "train") (distance near)))))))))

(def-test partitive-recipient
  "Peter sent the letter to two of my nurses."
  ((cat clause)
   (tense past)
   (proc ((type composite) (relation-type possessive) (lex "send")))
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

(def-test partitive-recipient-first
  "Peter sent two of my nurses the letter."
  ((cat clause)
   (tense past)
   (proc ((type composite) (relation-type possessive) (lex "send")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected {^ possessor})
            (possessor ((cat partitive)
                        (part ((cat common) (definite no) (cardinal ((value 2)))))
                        (part-of ((cat common)
                                  (lex "nurse")
                                  (number plural)
                                  (possessor ((cat personal-pronoun) (person first)))))))
            (possessed ((cat common) (lex "letter")))))))

(def-test number-recipient
  "Peter sent the letter to the two nurses."
  ((cat clause)
   (tense past)
   (proc ((type composite) (relation-type possessive) (lex "send")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected {^ possessor})
            (possessor ((cat common) (lex "nurse") (cardinal ((value 2)))))
            (possessed ((cat common) (lex "letter")))))
   (dative-move no)))

(def-test ordinal-recipient
  "Peter sent the letter to the second nurse."
  ((cat clause)
   (tense past)
   (proc ((type composite) (relation-type possessive) (lex "send")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected {^ possessor})
            (possessor ((cat common) (lex "nurse") (ordinal ((value 2)))))
            (possessed ((cat common) (lex "letter")))))
   (dative-move no)))

;; ============================================================
;; PRONOUNS AND WHAT THEY REFER TO
;; ============================================================
;; A pronoun with the index of another constituent agrees with it.  Its own number, person and
;; gender come first: the team ... they, the ship ... she.
;; An index path that leads to a role the clause does not have is not used.
;; gender neuter gives it, also with (animate yes).

(def-test pronoun-own-number-subject
  "The team opened the letter because they were tired."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common) (lex "team"))) (affected ((cat common) (lex "letter")))))
   (circum ((reason ((cat clause)
                     (tense past)
                     (proc ((type ascriptive)))
                     (partic ((carrier ((cat personal-pronoun)
                                        (index {^5 partic agent index})
                                        (number plural)))
                              (attribute ((cat ap) (lex "tired")))))))))))

(def-test pronoun-own-number
  "The team opened the letter for them."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common) (lex "team"))) (affected ((cat common) (lex "letter")))))
   (circum ((behalf ((cat pp)
                     (np ((cat personal-pronoun)
                          (index {^4 partic agent index})
                          (number plural)))))))))

(def-test pronoun-own-number-possessor
  "The team opened their letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common) (lex "team")))
            (affected ((cat common)
                       (possessor ((cat personal-pronoun)
                                   (index {^4 partic agent index})
                                   (number plural)))
                       (lex "letter")))))))

(def-test pronoun-own-reflexive
  "The team hurt itself."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "hurt")))
   (partic ((agent ((cat common) (lex "team")))
            (affected ((cat personal-pronoun) (index {^2 agent index}) (case reflexive)))))))

(def-test pronoun-own-gender-subject
  "The ship sank because she was old."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sink")))
   (partic ((agent ((cat common) (lex "ship")))))
   (circum ((reason ((cat clause)
                     (tense past)
                     (proc ((type ascriptive)))
                     (partic ((carrier ((cat personal-pronoun)
                                        (index {^5 partic agent index})
                                        (gender feminine)))
                              (attribute ((cat ap) (lex "old")))))))))))

(def-test pronoun-own-gender-possessor
  "The ship lost her crew."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "lose")))
   (partic ((agent ((cat common) (lex "ship")))
            (affected ((cat common)
                       (possessor ((cat personal-pronoun)
                                   (index {^4 partic agent index})
                                   (gender feminine)))
                       (lex "crew")))))))

(def-test pronoun-own-gender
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

(def-test pronoun-own-person
  "Ruth opened the letter for you."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (circum ((behalf ((cat pp)
                     (np ((cat personal-pronoun)
                          (index {^4 partic agent index})
                          (person second)))))))))

(def-test pronoun-own-no-role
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

(def-test pronoun-no-role
  "Ruth opened the letter for its victory."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (circum ((purpose ((cat pp)
                      (np ((cat common)
                           (possessor ((cat personal-pronoun)
                                       (index {^5 partic carrier index})))
                           (lex "victory")))))))))

(def-test pronoun-neuter
  "It slept."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat personal-pronoun) (animate yes) (gender neuter)))))))

(def-test pronoun-neuter-possessor
  "The dog hurt its leg."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "hurt")))
   (partic ((agent ((cat common) (animate yes) (lex "dog")))
            (affected ((cat common)
                       (possessor ((cat personal-pronoun)
                                   (index {^4 partic agent index})
                                   (gender neuter)))
                       (lex "leg")))))))

;; ============================================================
;; DATES AND TIMES
;; ============================================================
;; Of a date: modifier, qualifier, and a cardinal as day-num.
;; absolute-time: hour, minute, period (am or pm).  code/special.lisp.

(def-test date-modifier
  "Early June."
  ((cat date) (month ((lex "June"))) (modifier ((lex "early")))))

(def-test date-modifier-year
  "Around 1999."
  ((cat date) (year ((value 1999))) (modifier ((lex "around")))))

(def-test date-modifier-day
  "Last Friday night."
  ((cat date)
   (day-name ((lex "Friday")))
   (day-part ((lex "night")))
   (modifier ((cat adj) (lex "last")))))

(def-test date-cardinal
  "June 13."
  ((cat date) (month ((lex "June"))) (day-num ((cat cardinal) (value 13)))))

(def-test date-cardinal-year
  "June 13, 1999."
  ((cat date)
   (month ((lex "June")))
   (day-num ((cat cardinal) (value 13)))
   (year ((value 1999)))))

(def-test date-cardinal-full
  "Friday, June 13, 1999."
  ((cat date)
   (day-name ((lex "Friday")))
   (month ((lex "June")))
   (day-num ((cat cardinal) (value 13)))
   (year ((value 1999)))))

(def-test date-range
  "June 13 to 15."
  ((cat date)
   (month ((lex "June")))
   (day-num ((cat cardinal)
             (complex conjunction)
             (conjunction ((lex "to")))
             (distinct ~(((value 13)) ((value 15))))))))

(def-test date-qualifier
  "June of last year."
  ((cat date)
   (month ((lex "June")))
   (qualifier ((cat pp)
               (prep ((lex "of")))
               (np ((cat common)
                    (determiner none)
                    (describer ((lex "last")))
                    (lex "year")))))))

(def-test date-night
  "Friday the 13th, at night."
  ((cat date)
   (day-name ((lex "Friday")))
   (day-num ((value 13)))
   (day-part ((lex "night")))))

(def-test date-evening
  "Friday the 13th, in the evening."
  ((cat date)
   (day-name ((lex "Friday")))
   (day-num ((value 13)))
   (day-part ((lex "evening")))))

(def-test date-front
  "On June 13, 1999, Ruth left."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "leave")))
   (partic ((agent ((cat proper) (lex "Ruth")))))
   (circum ((time ((cat pp)
                   (position front)
                   (prep ((lex "on")))
                   (np ((cat date)
                        (month ((lex "June")))
                        (day-num ((cat cardinal) (value 13)))
                        (year ((value 1999)))))))))))

(def-test time-period
  "5:05 p.m."
  ((cat absolute-time) (hour ((value 5))) (minute ((value 5))) (period pm)))

(def-test time-24-hours
  "17:45."
  ((cat absolute-time) (hour ((value 17))) (minute ((value 45)))))

(def-test time-period-end
  "Ruth left at 5 p.m."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "leave")))
   (partic ((agent ((cat proper) (lex "Ruth")))))
   (circum ((time ((cat pp)
                   (prep ((lex "at")))
                   (np ((cat absolute-time) (hour ((value 5))) (period pm)))))))))

;; ============================================================
;; COORDINATION AND APPOSITION
;; ============================================================
;; pre-conj: a word before the first conjunct.
;; (joint yes) on a conjoined possessor: one 's at the end.
;; Adverbs, dates and measures can be conjoined; relaters of a conjunction of clauses.
;; code/complex.lisp.

(def-test both-and
  "Both Ruth and Peter."
  ((cat np)
   (complex conjunction)
   (pre-conj ((lex "both")))
   (distinct ~(((cat proper) (lex "Ruth")) ((cat proper) (lex "Peter"))))))

(def-test either-or
  "Either Ruth, Peter or Mary."
  ((cat np)
   (complex conjunction)
   (pre-conj ((lex "either")))
   (conjunction ((lex "or")))
   (distinct ~(((cat proper) (lex "Ruth"))
               ((cat proper) (lex "Peter"))
               ((cat proper) (lex "Mary"))))))

(def-test neither-nor
  "Neither Ruth nor Peter is tired."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat np)
                      (complex conjunction)
                      (pre-conj ((lex "neither")))
                      (conjunction ((lex "nor")))
                      (distinct ~(((cat proper) (lex "Ruth"))
                                  ((cat proper) (lex "Peter"))))))
            (attribute ((lex "tired")))))))

(def-test either-or-clause
  "Either Ruth slept or Peter left."
  ((cat clause)
   (complex conjunction)
   (pre-conj ((lex "either")))
   (conjunction ((lex "or")))
   (distinct ~(((tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper) (lex "Ruth"))))))
               ((tense past)
                (proc ((type material) (effective no) (lex "leave")))
                (partic ((agent ((cat proper) (lex "Peter"))))))))))

(def-test either-or-pp
  "Either in Paris or near the sea."
  ((cat pp)
   (complex conjunction)
   (conjunction ((lex "or")))
   (pre-conj ((lex "either")))
   (distinct ~(((prep ((lex "in"))) (np ((cat proper) (lex "Paris"))))
               ((prep ((lex "near"))) (np ((cat common) (lex "sea"))))))))

(def-test both-and-ap
  "Both old and tired."
  ((cat ap)
   (complex conjunction)
   (pre-conj ((lex "both")))
   (distinct ~(((lex "old")) ((lex "tired"))))))

(def-test joint-possessor
  "Ruth and Peter's car."
  ((cat common)
   (lex "car")
   (possessor ((cat np)
               (complex conjunction)
               (joint yes)
               (distinct ~(((cat proper) (lex "Ruth")) ((cat proper) (lex "Peter"))))))))

(def-test separate-possessors
  "Ruth's and Peter's cars."
  ((cat common)
   (lex "car")
   (number plural)
   (possessor ((cat np)
               (complex conjunction)
               (distinct ~(((cat proper) (lex "Ruth")) ((cat proper) (lex "Peter"))))))))

(def-test conjunction-relater
  "However, Ruth slept and Peter left."
  ((cat clause)
   (complex conjunction)
   (relaters ((time ((cat adv) (lex "however")))))
   (distinct ~(((tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper) (lex "Ruth"))))))
               ((tense past)
                (proc ((type material) (effective no) (lex "leave")))
                (partic ((agent ((cat proper) (lex "Peter"))))))))))

(def-test conjunction-adverbs
  "Ruth opened the letter slowly and very carefully."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (lex "Ruth"))) (affected ((cat common) (lex "letter")))))
   (circum ((manner ((cat adv)
                     (complex conjunction)
                     (distinct ~(((lex "slowly"))
                                 ((lex "carefully") (modifier ((lex "very"))))))))))))

(def-test conjunction-adverbs-three
  "Ruth opened the letter slowly, quietly and carefully."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (lex "Ruth"))) (affected ((cat common) (lex "letter")))))
   (circum ((manner ((cat adv)
                     (complex conjunction)
                     (distinct ~(((lex "slowly")) ((lex "quietly")) ((lex "carefully"))))))))))

(def-test conjunction-dates
  "Monday or Tuesday."
  ((cat date)
   (complex conjunction)
   (conjunction ((lex "or")))
   (distinct ~(((day-name ((lex "Monday")))) ((day-name ((lex "Tuesday"))))))))

(def-test conjunction-dates-pp
  "On Monday and Tuesday."
  ((cat pp)
   (prep ((lex "on")))
   (np ((cat date)
        (complex conjunction)
        (distinct ~(((day-name ((lex "Monday")))) ((day-name ((lex "Tuesday"))))))))))

(def-test conjunction-measures
  "Three dollars or two pounds."
  ((cat measure)
   (complex conjunction)
   (conjunction ((lex "or")))
   (distinct ~(((quantity ((value 3))) (unit ((lex "dollar"))))
               ((quantity ((value 2))) (unit ((lex "pound"))))))))

(def-test apposition-three
  "My friend the painter Peter Smith."
  ((cat np)
   (complex apposition)
   (restrictive yes)
   (distinct ~(((cat common)
                (possessor ((cat personal-pronoun) (person first)))
                (lex "friend"))
               ((cat common) (lex "painter"))
               ((cat person-name)
                (first-name ((lex "Peter")))
                (last-name ((lex "Smith"))))))))

(def-test apposition-three-commas
  "My friend, the doctor, Peter."
  ((cat np)
   (complex apposition)
   (restrictive no)
   (distinct ~(((cat common)
                (possessor ((cat personal-pronoun) (person first)))
                (lex "friend"))
               ((cat common) (lex "doctor"))
               ((cat proper) (lex "Peter"))))))

;; ============================================================
;; NUMBER OF CONJUNCTIONS AND APPOSITIONS
;; ============================================================
;; With and it is plural; with or, nor and but the last conjunct decides, in an apposition the
;; first: complex-number in code/complex.lisp.  (number ...) in the input overrides it.

(def-test conjunction-number
  "Ruth and Peter are tired."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common)
                      (complex conjunction)
                      (distinct ~(((cat proper)
                                   (animate yes)
                                   (gender feminine)
                                   (lex "Ruth"))
                                  ((cat proper)
                                   (animate yes)
                                   (gender masculine)
                                   (lex "Peter"))))))
            (attribute ((cat ap) (lex "tired")))))))

(def-test conjunction-number-or
  "Ruth, Peter or Anna is tired."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common)
                      (complex conjunction)
                      (conjunction ((lex "or")))
                      (distinct ~(((cat proper)
                                   (animate yes)
                                   (gender feminine)
                                   (lex "Ruth"))
                                  ((cat proper)
                                   (animate yes)
                                   (gender masculine)
                                   (lex "Peter"))
                                  ((cat proper) (lex "Anna"))))))
            (attribute ((cat ap) (lex "tired")))))))

(def-test conjunction-number-question
  "Do Ruth and Peter sleep?"
  ((cat clause)
   (mood yes-no)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat np)
                    (complex conjunction)
                    (distinct ~(((cat proper)
                                 (lex "Ruth")
                                 (gender feminine)
                                 (animate yes))
                                ((cat proper)
                                 (lex "Peter")
                                 (gender masculine)
                                 (animate yes))))))))))

(def-test conjunction-number-passive
  "The letter and the book were opened by Ruth."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open") (voice passive)))
   (partic ((agent ((cat proper) (lex "Ruth") (gender feminine) (animate yes)))
            (affected ((cat np)
                       (complex conjunction)
                       (distinct ~(((cat common) (lex "letter"))
                                   ((cat common) (lex "book"))))))))))

(def-test conjunction-number-nor
  "Neither Ruth nor Peter is tired."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat np)
                      (complex conjunction)
                      (conjunction ((lex "nor")))
                      (pre-conj ((lex "neither")))
                      (distinct ~(((cat proper)
                                   (lex "Ruth")
                                   (gender feminine)
                                   (animate yes))
                                  ((cat proper)
                                   (lex "Peter")
                                   (gender masculine)
                                   (animate yes))))))
            (attribute ((cat ap) (lex "tired")))))))

(def-test conjunction-number-or-plural
  "Ruth or the sisters are tired."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat np)
                      (complex conjunction)
                      (conjunction ((lex "or")))
                      (distinct ~(((cat proper)
                                   (lex "Ruth")
                                   (gender feminine)
                                   (animate yes))
                                  ((cat common)
                                   (lex "sister")
                                   (number plural)
                                   (animate yes))))))
            (attribute ((cat ap) (lex "tired")))))))

(def-test conjunction-number-or-first
  "The sisters or Ruth is tired."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat np)
                      (complex conjunction)
                      (conjunction ((lex "or")))
                      (distinct ~(((cat common)
                                   (lex "sister")
                                   (number plural)
                                   (animate yes))
                                  ((cat proper)
                                   (lex "Ruth")
                                   (gender feminine)
                                   (animate yes))))))
            (attribute ((cat ap) (lex "tired")))))))

(def-test conjunction-number-or-person
  "Ruth or I am tired."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat np)
                      (complex conjunction)
                      (conjunction ((lex "or")))
                      (distinct ~(((cat proper)
                                   (lex "Ruth")
                                   (gender feminine)
                                   (animate yes))
                                  ((cat personal-pronoun)
                                   (person first)
                                   (number singular)
                                   (animate yes))))))
            (attribute ((cat ap) (lex "tired")))))))

(def-test conjunction-number-as-well-as
  "Ruth as well as the sisters is tired."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat np)
                      (complex conjunction)
                      (conjunction ((lex "as well as")))
                      (distinct ~(((cat proper)
                                   (lex "Ruth")
                                   (gender feminine)
                                   (animate yes))
                                  ((cat common)
                                   (lex "sister")
                                   (number plural)
                                   (animate yes))))))
            (attribute ((cat ap) (lex "tired")))))))

(def-test conjunction-number-nested
  "Anna or Ruth and Peter are tired."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat np)
                      (complex conjunction)
                      (conjunction ((lex "or")))
                      (distinct ~(((cat proper)
                                   (lex "Anna")
                                   (gender feminine)
                                   (animate yes))
                                  ((cat np)
                                   (complex conjunction)
                                   (distinct ~(((cat proper)
                                                (lex "Ruth")
                                                (gender feminine)
                                                (animate yes))
                                               ((cat proper)
                                                (lex "Peter")
                                                (gender masculine)
                                                (animate yes)))))))))
            (attribute ((cat ap) (lex "tired")))))))

(def-test conjunction-number-given
  "The letter and the book is here."
  ((cat clause)
   (proc ((type locative)))
   (partic ((located ((cat np)
                      (complex conjunction)
                      (number singular)
                      (distinct ~(((cat common) (lex "letter"))
                                  ((cat common) (lex "book"))))))
            (location ((cat adv) (lex "here")))))))

(def-test conjunction-number-one
  "The sisters are tired."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat np)
                      (complex conjunction)
                      (distinct ~(((cat common)
                                   (lex "sister")
                                   (number plural)
                                   (animate yes))))))
            (attribute ((cat ap) (lex "tired")))))))

(def-test conjunction-number-clauses
  "That Ruth slept, that Peter slept and that Anna slept is strange."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat clause)
                      (complex conjunction)
                      (distinct ~(((cat clause)
                                   (tense past)
                                   (mood bound-nominal)
                                   (proc ((type material) (effective no) (lex "sleep")))
                                   (partic ((agent ((cat proper)
                                                    (lex "Ruth")
                                                    (gender feminine)
                                                    (animate yes))))))
                                  ((cat clause)
                                   (tense past)
                                   (mood bound-nominal)
                                   (proc ((type material) (effective no) (lex "sleep")))
                                   (partic ((agent ((cat proper)
                                                    (lex "Peter")
                                                    (gender masculine)
                                                    (animate yes))))))
                                  ((cat clause)
                                   (tense past)
                                   (mood bound-nominal)
                                   (proc ((type material) (effective no) (lex "sleep")))
                                   (partic ((agent ((cat proper)
                                                    (lex "Anna")
                                                    (gender feminine)
                                                    (animate yes))))))))))
            (attribute ((cat ap) (lex "strange")))))))

(def-test conjunction-number-heads
  "The king, queen and nurse are tired."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common)
                      (number plural)
                      (head ((complex conjunction)
                             (cat np-head)
                             (distinct ~(((cat noun) (lex "king"))
                                         ((cat noun) (lex "queen"))
                                         ((cat noun) (lex "nurse"))))))))
            (attribute ((cat ap) (lex "tired")))))))

(def-test conjunction-partitives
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

(def-test conjunction-names
  "Ruth and Peter are good."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat trivial-proper)
                      (complex conjunction)
                      (distinct ~(((cat trivial-proper) (lex "Ruth"))
                                  ((cat trivial-proper) (lex "Peter"))))))
            (attribute ((cat ap) (lex "good")))))))

(def-test apposition-number
  "The nurses, the sisters, are tired."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat np)
                      (complex apposition)
                      (restrictive no)
                      (distinct ~(((cat common) (lex "nurse") (number plural))
                                  ((cat common)
                                   (lex "sister")
                                   (number plural)
                                   (animate yes))))))
            (attribute ((cat ap) (lex "tired")))))))

(def-test apposition-person
  "I, Ruth, am tired."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat np)
                      (complex apposition)
                      (restrictive no)
                      (distinct ~(((cat personal-pronoun)
                                   (person first)
                                   (number singular)
                                   (animate yes))
                                  ((cat proper)
                                   (lex "Ruth")
                                   (gender feminine)
                                   (animate yes))))))
            (attribute ((cat ap) (lex "tired")))))))

(def-test conjunction-pronoun
  "Ruth and Peter opened the letter because they were tired."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common)
                    (complex conjunction)
                    (distinct ~(((cat proper)
                                 (lex "Ruth")
                                 (gender feminine)
                                 (animate yes))
                                ((cat proper)
                                 (lex "Peter")
                                 (gender masculine)
                                 (animate yes))))))
            (affected ((cat common) (lex "letter")))))
   (circum ((reason ((cat clause)
                     (position end)
                     (mood bound-adverbial)
                     (tense past)
                     (proc ((type ascriptive)))
                     (partic ((carrier ((cat personal-pronoun)
                                        (index {^5 partic agent index})))
                              (attribute ((cat ap) (lex "tired")))))))))))

(def-test conjunction-possessive
  "Ruth and Peter opened their letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common)
                    (complex conjunction)
                    (distinct ~(((cat proper)
                                 (lex "Ruth")
                                 (gender feminine)
                                 (animate yes))
                                ((cat proper)
                                 (lex "Peter")
                                 (gender masculine)
                                 (animate yes))))))
            (affected ((cat common)
                       (lex "letter")
                       (possessor ((cat personal-pronoun) (index {^3 agent index})))))))))

(def-test conjunction-or-possessive
  "Ruth or Peter opened his letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common)
                    (complex conjunction)
                    (conjunction ((lex "or")))
                    (distinct ~(((cat proper)
                                 (lex "Ruth")
                                 (gender feminine)
                                 (animate yes))
                                ((cat proper)
                                 (lex "Peter")
                                 (gender masculine)
                                 (animate yes))))))
            (affected ((cat common)
                       (lex "letter")
                       (possessor ((cat personal-pronoun) (index {^3 agent index})))))))))

(def-test conjunction-person
  "Ruth and I opened our letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common)
                    (complex conjunction)
                    (distinct ~(((cat proper)
                                 (lex "Ruth")
                                 (gender feminine)
                                 (animate yes))
                                ((cat personal-pronoun) (person first))))))
            (affected ((cat common)
                       (lex "letter")
                       (possessor ((cat personal-pronoun) (index {^3 agent index})))))))))

(def-test apposition-possessive
  "Ruth, my sister, opened her letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common)
                    (complex apposition)
                    (restrictive no)
                    (distinct ~(((cat proper)
                                 (lex "Ruth")
                                 (gender feminine)
                                 (animate yes))
                                ((cat common)
                                 (lex "sister")
                                 (gender feminine)
                                 (animate yes)
                                 (possessor ((cat personal-pronoun) (person first))))))))
            (affected ((cat common)
                       (lex "letter")
                       (possessor ((cat personal-pronoun) (index {^3 agent index})))))))))

(def-test partitive-possessive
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

(def-test reflexive-verb-conjunction
  "Ruth and Peter washed themselves."
  ((cat clause)
   (tense past)
   (proc ((type material) (reflexive yes) (lex "wash")))
   (partic ((agent ((cat common)
                    (complex conjunction)
                    (distinct ~(((cat proper)
                                 (lex "Ruth")
                                 (gender feminine)
                                 (animate yes))
                                ((cat proper)
                                 (lex "Peter")
                                 (gender masculine)
                                 (animate yes))))))))))

(def-test reflexive-verb-cardinal
  "20 nurses washed themselves."
  ((cat clause)
   (tense past)
   (proc ((type material) (reflexive yes) (lex "wash")))
   (partic ((agent ((cat common) (cardinal ((value 20))) (lex "nurse") (definite no)))))))

(def-test reflexive-verb-apposition
  "Ruth, my sister, washed herself."
  ((cat clause)
   (tense past)
   (proc ((type material) (reflexive yes) (lex "wash")))
   (partic ((agent ((cat common)
                    (complex apposition)
                    (restrictive no)
                    (distinct ~(((cat proper)
                                 (lex "Ruth")
                                 (gender feminine)
                                 (animate yes))
                                ((cat common)
                                 (lex "sister")
                                 (gender feminine)
                                 (animate yes)
                                 (possessor ((cat personal-pronoun) (person first))))))))))))

;; ============================================================
;; ELLIPSIS IN CONJOINED CLAUSES
;; ============================================================
;; The verb or the subject of a conjunct is left out if it is the same as in the one before, in a
;; list only if this holds for all: same-verb and same-subject in code/types.lisp.
;; (verbal-ellipsis no) and (subject-ellipsis no) in the conjunction prevent it.

(def-test ellipsis-verb
  "Ruth opened the letter and Peter the door."
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept ruth)))))
                         (affected ((cat common)
                                    (lex "letter")
                                    (index ((concept letter))))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (gender masculine)
                                 (lex "Peter")
                                 (index ((concept peter)))))
                         (affected ((cat common) (lex "door") (index ((concept door))))))))))))

(def-test ellipsis-verb-negative
  "Ruth opened the letter and Peter didn't open the door."
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept ruth)))))
                         (affected ((cat common)
                                    (lex "letter")
                                    (index ((concept letter))))))))
               ((cat clause)
                (tense past)
                (polarity negative)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (gender masculine)
                                 (lex "Peter")
                                 (index ((concept peter)))))
                         (affected ((cat common) (lex "door") (index ((concept door))))))))))))

(def-test ellipsis-verb-tense
  "Ruth opened the letter and Peter will open the door."
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept ruth)))))
                         (affected ((cat common)
                                    (lex "letter")
                                    (index ((concept letter))))))))
               ((cat clause)
                (tense future)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (gender masculine)
                                 (lex "Peter")
                                 (index ((concept peter)))))
                         (affected ((cat common) (lex "door") (index ((concept door))))))))))))

(def-test ellipsis-verb-modal
  "Ruth can open the letter and Peter must open the door."
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (epistemic-modality "can")
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept ruth)))))
                         (affected ((cat common)
                                    (lex "letter")
                                    (index ((concept letter))))))))
               ((cat clause)
                (deontic-modality duty)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (gender masculine)
                                 (lex "Peter")
                                 (index ((concept peter)))))
                         (affected ((cat common) (lex "door") (index ((concept door))))))))))))

(def-test ellipsis-verb-modal-same
  "Ruth can open the letter and Peter the door."
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (epistemic-modality "can")
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept ruth)))))
                         (affected ((cat common)
                                    (lex "letter")
                                    (index ((concept letter))))))))
               ((cat clause)
                (epistemic-modality "can")
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (gender masculine)
                                 (lex "Peter")
                                 (index ((concept peter)))))
                         (affected ((cat common) (lex "door") (index ((concept door))))))))))))

(def-test ellipsis-verb-adverb
  "Ruth opened the letter and Peter never opened the door."
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept ruth)))))
                         (affected ((cat common)
                                    (lex "letter")
                                    (index ((concept letter))))))))
               ((cat clause)
                (tense past)
                (adverb ((lex "never")))
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (gender masculine)
                                 (lex "Peter")
                                 (index ((concept peter)))))
                         (affected ((cat common) (lex "door") (index ((concept door))))))))))))

(def-test ellipsis-verb-voice
  "Ruth opened the letter and the door was opened by Peter."
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept ruth)))))
                         (affected ((cat common)
                                    (lex "letter")
                                    (index ((concept letter))))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (voice passive) (lex "open")))
                (partic ((agent ((cat proper)
                                 (gender masculine)
                                 (lex "Peter")
                                 (index ((concept peter)))))
                         (affected ((cat common) (lex "door") (index ((concept door))))))))))))

(def-test ellipsis-verb-object
  "Ruth opened the letter and Peter opened the letter."
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (lex "Ruth")
                                 (gender feminine)
                                 (animate yes)
                                 (index ((concept ruth)))))
                         (affected ((cat common)
                                    (lex "letter")
                                    (index ((concept letter))))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (lex "Peter")
                                 (gender masculine)
                                 (animate yes)
                                 (index ((concept peter)))))
                         (affected ((cat common)
                                    (lex "letter")
                                    (index ((concept letter))))))))))))

(def-test ellipsis-verb-transitive
  "Ruth reads the book and Peter reads in the garden."
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (proc ((type material) (lex "read")))
                (partic ((agent ((cat proper) (gender feminine) (lex "Ruth")))
                         (affected ((cat common) (lex "book"))))))
               ((cat clause)
                (proc ((type material) (effective no) (lex "read")))
                (partic ((agent ((cat proper) (gender masculine) (lex "Peter")))))
                (circum ((location ((cat pp)
                                    (prep ((lex "in")))
                                    (np ((cat common) (lex "garden"))))))))))))

(def-test ellipsis-verb-particle
  "Ruth turned the light on and Peter the radio."
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (particle "on") (lex "turn")))
                (partic ((agent ((cat proper) (gender feminine) (lex "Ruth")))
                         (affected ((cat common) (lex "light"))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (particle "on") (lex "turn")))
                (partic ((agent ((cat proper) (gender masculine) (lex "Peter")))
                         (affected ((cat common) (lex "radio"))))))))))

(def-test ellipsis-verb-time
  "Ruth slept on Monday and Peter on Tuesday."
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept ruth)))))))
                (circum ((time ((cat pp)
                                (position end)
                                (prep ((lex "on")))
                                (np ((cat basic-proper) (lex "Monday"))))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (gender masculine)
                                 (lex "Peter")
                                 (index ((concept peter)))))))
                (circum ((time ((cat pp)
                                (position end)
                                (prep ((lex "on")))
                                (np ((cat basic-proper) (lex "Tuesday"))))))))))))

(def-test ellipsis-verb-three
  "Ruth opened the letter, Peter the door and Dan the parcel."
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper) (gender feminine) (lex "Ruth")))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper) (gender masculine) (lex "Peter")))
                         (affected ((cat common) (lex "door"))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper) (gender masculine) (lex "Dan")))
                         (affected ((cat common) (lex "parcel"))))))))))

(def-test ellipsis-verb-three-negative
  "Ruth opened the letter, Peter didn't open the door and Dan opened the parcel."
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper) (gender feminine) (lex "Ruth")))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (tense past)
                (polarity negative)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper) (gender masculine) (lex "Peter")))
                         (affected ((cat common) (lex "door"))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper) (gender masculine) (lex "Dan")))
                         (affected ((cat common) (lex "parcel"))))))))))

(def-test ellipsis-verb-no
  "Ruth opened the letter, Peter opened the door and Dan opened the parcel."
  ((cat clause)
   (complex conjunction)
   (verbal-ellipsis no)
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper) (gender feminine) (lex "Ruth")))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper) (gender masculine) (lex "Peter")))
                         (affected ((cat common) (lex "door"))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper) (gender masculine) (lex "Dan")))
                         (affected ((cat common) (lex "parcel"))))))))))

(def-test ellipsis-subject
  "Ruth opened the letter and closed the door."
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept ruth)))))
                         (affected ((cat common)
                                    (lex "letter")
                                    (index ((concept letter))))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (lex "close")))
                (partic ((agent ((cat proper)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept ruth)))))
                         (affected ((cat common) (lex "door") (index ((concept door))))))))))))

(def-test ellipsis-subject-index
  "Ruth opened the letter and closed the door."
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept ruth)))))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (lex "close")))
                (partic ((agent ((cat proper)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept ruth)))))
                         (affected ((cat common) (lex "door"))))))))))

(def-test ellipsis-subject-pronoun
  "Ruth opened the letter and she closed the door."
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept ruth)))))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (lex "close")))
                (partic ((agent ((cat personal-pronoun)
                                 (gender feminine)
                                 (index ((concept ruth)))))
                         (affected ((cat common) (lex "door"))))))))))

(def-test ellipsis-subject-three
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

(def-test ellipsis-subject-one-other
  "Ruth opened the letter, Ruth closed the door and Peter slept."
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
                (partic ((agent ((cat proper) (gender masculine) (lex "Peter"))))))))))

(def-test ellipsis-subject-embedded
  "Ruth slept because Peter opened the letter and closed the door."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper)
                    (lex "Ruth")
                    (gender feminine)
                    (animate yes)
                    (index ((concept ruth)))))))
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
                                           (affected ((cat common)
                                                      (lex "letter")
                                                      (index ((concept letter))))))))
                                 ((cat clause)
                                  (tense past)
                                  (proc ((type material) (lex "close")))
                                  (partic ((agent ((cat proper)
                                                   (lex "Peter")
                                                   (gender masculine)
                                                   (animate yes)
                                                   (index ((concept peter)))))
                                           (affected ((cat common)
                                                      (lex "door")
                                                      (index ((concept door))))))))))))))))

(def-test ellipsis-both
  "Ruth opened the letter and the door."
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept ruth)))))
                         (affected ((cat common)
                                    (lex "letter")
                                    (index ((concept letter))))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept ruth)))))
                         (affected ((cat common) (lex "door") (index ((concept door))))))))))))

(def-test ellipsis-both-dative
  "Ruth gave Peter a book and Ann a pen."
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type composite) (lex "give") (relation-type possessive)))
                (partic ((agent ((cat proper)
                                 (lex "Ruth")
                                 (gender feminine)
                                 (animate yes)
                                 (index ((concept ruth)))))
                         (affected ((cat proper)
                                    (lex "Peter")
                                    (gender masculine)
                                    (animate yes)
                                    (index ((concept peter)))))
                         (possessor {^ affected})
                         (possessed ((cat common)
                                     (lex "book")
                                     (definite no)
                                     (index ((concept book))))))))
               ((cat clause)
                (tense past)
                (proc ((type composite) (lex "give") (relation-type possessive)))
                (partic ((agent ((cat proper)
                                 (lex "Ruth")
                                 (gender feminine)
                                 (animate yes)
                                 (index ((concept ruth)))))
                         (affected ((cat proper)
                                    (lex "Ann")
                                    (gender feminine)
                                    (animate yes)
                                    (index ((concept ann)))))
                         (possessor {^ affected})
                         (possessed ((cat common)
                                     (lex "pen")
                                     (definite no)
                                     (index ((concept pen))))))))))))

(def-test ellipsis-question
  "Did Ruth open the letter and Peter the door?"
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (tense past)
                (mood yes-no)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper) (gender feminine) (lex "Ruth")))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (tense past)
                (mood yes-no)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper) (gender masculine) (lex "Peter")))
                         (affected ((cat common) (lex "door"))))))))))

(def-test ellipsis-question-subject
  "Did Ruth open the letter and close the door?"
  ((cat clause)
   (complex conjunction)
   (mood yes-no)
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept ruth)))))
                         (affected ((cat common)
                                    (lex "letter")
                                    (index ((concept letter))))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (lex "close")))
                (partic ((agent ((cat proper)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept ruth)))))
                         (affected ((cat common) (lex "door") (index ((concept door))))))))))))

(def-test ellipsis-question-tense
  "Did Ruth open the letter and will Ruth close the door?"
  ((cat clause)
   (complex conjunction)
   (mood yes-no)
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept ruth)))))
                         (affected ((cat common)
                                    (lex "letter")
                                    (index ((concept letter))))))))
               ((cat clause)
                (tense future)
                (proc ((type material) (lex "close")))
                (partic ((agent ((cat proper)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept ruth)))))
                         (affected ((cat common) (lex "door") (index ((concept door))))))))))))

(def-test conjoined-questions
  "What did Ruth open and what did Peter close?"
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (mood wh)
                (scope {^ partic affected})
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept ruth)))))
                         (affected ((cat common)
                                    (lex "letter")
                                    (index ((concept letter))))))))
               ((cat clause)
                (mood wh)
                (scope {^ partic affected})
                (tense past)
                (proc ((type material) (lex "close")))
                (partic ((agent ((cat proper)
                                 (gender masculine)
                                 (lex "Peter")
                                 (index ((concept peter)))))
                         (affected ((cat common) (lex "door") (index ((concept door))))))))))))

(def-test conjoined-questions-yes-no
  "What did Ruth open and did Peter close the door?"
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (mood wh)
                (scope {^ partic affected})
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept ruth)))))
                         (affected ((cat common)
                                    (lex "letter")
                                    (index ((concept letter))))))))
               ((cat clause)
                (mood yes-no)
                (tense past)
                (proc ((type material) (lex "close")))
                (partic ((agent ((cat proper)
                                 (gender masculine)
                                 (lex "Peter")
                                 (index ((concept peter)))))
                         (affected ((cat common) (lex "door") (index ((concept door))))))))))))

;; ============================================================
;; VERB PHRASE ELLIPSIS
;; ============================================================
;; (verb-phrase-ellipsis yes) in a clause leaves out the verb and what goes with it.  Said are the subject, the
;; auxiliaries (do if there is none), to in an infinitive, the main verb be, the other adverbs and circum.
;; Never done if the input does not ask for it.  See code/clause.lisp.  In "<fail>" nothing could stand for the
;; verb, or a focusing adverb is on something that is not said.

(def-test vp-ellipsis-too
  "Ruth slept and Peter did too."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))))))
               ((cat clause)
                (tense past)
                (verb-phrase-ellipsis yes)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter")))))
                (focusing-1 ((lex "too") (on {^2 partic agent}))))))))

(def-test vp-ellipsis-too-object
  "Ruth opened the letter and Peter did too."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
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
                (verb-phrase-ellipsis yes)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter")))
                         (affected ((cat common) (lex "letter")))))
                (focusing-1 ((lex "too") (on {^2 partic agent}))))))))

(def-test vp-ellipsis-but
  "Ruth can, but Peter can't."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "but") (punctuation ((before ",")))))
   (distinct ~(((cat clause)
                (tense present)
                (epistemic-modality "can")
                (verb-phrase-ellipsis yes)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))))))
               ((cat clause)
                (tense present)
                (epistemic-modality "can")
                (polarity negative)
                (verb-phrase-ellipsis yes)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter"))))))))))

(def-test vp-ellipsis-same-subject
  "Ruth can sleep and will."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (distinct ~(((cat clause)
                (tense present)
                (epistemic-modality "can")
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept ruth))))))))
               ((cat clause)
                (tense future)
                (verb-phrase-ellipsis yes)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept ruth))))))))))))

(def-test vp-ellipsis-pronoun
  "Ruth hasn't opened the letter but she will."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "but")))
   (distinct ~(((cat clause)
                (tense present-perfect)
                (polarity negative)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept ruth)))))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (tense future)
                (verb-phrase-ellipsis yes)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat personal-pronoun)
                                 (gender feminine)
                                 (index {^3 ~1 partic agent index})))
                         (affected ((cat common) (lex "letter"))))))))))

(def-test vp-ellipsis-three
  "Ruth slept, Peter did and Dan didn't."
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))))))
               ((cat clause)
                (tense past)
                (verb-phrase-ellipsis yes)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter"))))))
               ((cat clause)
                (tense past)
                (polarity negative)
                (verb-phrase-ellipsis yes)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Dan"))))))))))

(def-test vp-ellipsis-first-clause
  "Peter did and Ruth opened the letter."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (distinct ~(((cat clause)
                (tense past)
                (verb-phrase-ellipsis yes)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter")))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")))
                         (affected ((cat common) (lex "letter"))))))))))

(def-test vp-ellipsis-negative
  "Peter didn't."
  ((cat clause)
   (tense past)
   (polarity negative)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat common) (lex "letter")))))))

(def-test vp-ellipsis-either
  "Peter didn't either."
  ((cat clause)
   (tense past)
   (polarity negative)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "too") (on {^2 partic agent})))))

(def-test vp-ellipsis-present
  "Peter does too."
  ((cat clause)
   (tense present)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "too") (on {^2 partic agent})))))

(def-test vp-ellipsis-perfect
  "Peter has too."
  ((cat clause)
   (tense present-perfect)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "too") (on {^2 partic agent})))))

(def-test vp-ellipsis-perfect-pronoun
  "She has too."
  ((cat clause)
   (tense present-perfect)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (gender feminine)))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "too") (on {^2 partic agent})))))

(def-test vp-ellipsis-perfect-negative
  "She hasn't."
  ((cat clause)
   (tense present-perfect)
   (polarity negative)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (gender feminine)))
            (affected ((cat common) (lex "letter")))))))

(def-test vp-ellipsis-future
  "She will too."
  ((cat clause)
   (tense future)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (gender feminine)))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "too") (on {^2 partic agent})))))

(def-test vp-ellipsis-future-perfect
  "She'll have too."
  ((cat clause)
   (tense future-perfect)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (gender feminine)))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "too") (on {^2 partic agent})))))

(def-test vp-ellipsis-progressive
  "She is too."
  ((cat clause)
   (tense present-progressive)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (gender feminine)))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "too") (on {^2 partic agent})))))

(def-test vp-ellipsis-progressive-negative
  "I'm not."
  ((cat clause)
   (tense present-progressive)
   (polarity negative)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (person first) (number singular)))
            (affected ((cat common) (lex "letter")))))))

(def-test vp-ellipsis-perfect-progressive
  "Peter has been too."
  ((cat clause)
   (tense present-perfect-progressive)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "too") (on {^2 partic agent})))))

(def-test vp-ellipsis-modal
  "Peter must have too."
  ((cat clause)
   (tense past)
   (epistemic-modality "must")
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "too") (on {^2 partic agent})))))

(def-test vp-ellipsis-modal-could
  "Even Peter could have."
  ((cat clause)
   (tense past)
   (epistemic-modality "could")
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "even") (on {^2 partic agent})))))

(def-test vp-ellipsis-going-to
  "Peter is going to."
  ((cat clause)
   (tense future)
   (epistemic-modality "is going to")
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat common) (lex "letter")))))))

(def-test vp-ellipsis-passive
  "The letter was opened by Ruth and the parcel was too."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (distinct ~(((cat clause)
                (tense past)
                (focus {^ partic affected})
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (tense past)
                (focus {^ partic affected})
                (verb-phrase-ellipsis yes)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter")))
                         (affected ((cat common) (lex "parcel")))))
                (focusing-1 ((lex "too") (on {^2 partic affected}))))))))

(def-test vp-ellipsis-passive-perfect
  "The letter has been too."
  ((cat clause)
   (tense present-perfect)
   (focus {^ partic affected})
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "too") (on {^2 partic affected})))))

(def-test vp-ellipsis-passive-progressive
  "The letter was too."
  ((cat clause)
   (tense past-progressive)
   (focus {^ partic affected})
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "too") (on {^2 partic affected})))))

(def-test vp-ellipsis-be
  "Peter is too."
  ((cat clause)
   (tense present)
   (verb-phrase-ellipsis yes)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (attribute ((cat ap) (lex "tired")))))
   (focusing-1 ((lex "too") (on {^2 partic carrier})))))

(def-test vp-ellipsis-be-negative
  "Peter isn't."
  ((cat clause)
   (tense present)
   (polarity negative)
   (verb-phrase-ellipsis yes)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (attribute ((cat ap) (lex "tired")))))))

(def-test vp-ellipsis-be-perfect
  "Peter has been too."
  ((cat clause)
   (tense present-perfect)
   (verb-phrase-ellipsis yes)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (attribute ((cat ap) (lex "tired")))))
   (focusing-1 ((lex "too") (on {^2 partic carrier})))))

(def-test vp-ellipsis-be-progressive
  "Peter was too."
  ((cat clause)
   (tense past-progressive)
   (verb-phrase-ellipsis yes)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (attribute ((cat ap) (lex "tired")))))
   (focusing-1 ((lex "too") (on {^2 partic carrier})))))

(def-test vp-ellipsis-locative
  "Peter is too."
  ((cat clause)
   (tense present)
   (verb-phrase-ellipsis yes)
   (proc ((type locative)))
   (partic ((located ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))))
   (focusing-1 ((lex "too") (on {^2 partic located})))))

(def-test vp-ellipsis-recipient
  "Ruth did."
  ((cat clause)
   (verb-phrase-ellipsis yes)
   (tense past)
   (proc ((type composite) (relation-type possessive) (lex "give")))
   (dative-move no)
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat proper) (animate yes) (gender masculine) (lex "Sam")))
            (possessor {^ affected})
            (possessed ((cat common) (lex "letter")))))))

(def-test vp-ellipsis-reflexive
  "Peter hurt himself and Ruth did too."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (reflexive yes) (lex "hurt")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter"))))))
               ((cat clause)
                (tense past)
                (verb-phrase-ellipsis yes)
                (proc ((type material) (reflexive yes) (lex "hurt")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")))))
                (focusing-1 ((lex "too") (on {^2 partic agent}))))))))

(def-test vp-ellipsis-manner
  "Peter did."
  ((cat clause)
   (tense past)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat common) (lex "letter")))))
   (pred-modif ((manner ((cat adv) (lex "carefully")))))))

(def-test vp-ellipsis-particle
  "Peter did."
  ((cat clause)
   (tense past)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "pick") (particle "up")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat common) (lex "letter")))))))

(def-test vp-ellipsis-adverb
  "Peter never did."
  ((cat clause)
   (tense past)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat common) (lex "letter")))))
   (adverb ((lex "never")))))

(def-test vp-ellipsis-adverb-be
  "Peter always is."
  ((cat clause)
   (tense present)
   (verb-phrase-ellipsis yes)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (attribute ((cat ap) (lex "tired")))))
   (adverb ((lex "always")))))

(def-test vp-ellipsis-adverb-perfect
  "Peter never has."
  ((cat clause)
   (tense present-perfect)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat common) (lex "letter")))))
   (adverb ((lex "never")))))

(def-test vp-ellipsis-adverb-modal
  "Peter probably will."
  ((cat clause)
   (tense future)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat common) (lex "letter")))))
   (adverb ((lex "probably")))))

(def-test vp-ellipsis-pre-adverb
  "Peter still hasn't."
  ((cat clause)
   (tense present-perfect)
   (polarity negative)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat common) (lex "letter")))))
   (pre-adverb ((lex "still")))))

(def-test vp-ellipsis-mid-adverbial
  "She did yesterday."
  ((cat clause)
   (tense past)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (gender feminine)))
            (affected ((cat common) (lex "letter")))))
   (mid-adverbial ((lex "yesterday")))))

(def-test vp-ellipsis-also
  "Peter also did."
  ((cat clause)
   (tense past)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "also") (on {^2 partic agent})))))

(def-test vp-ellipsis-only
  "Only Peter did."
  ((cat clause)
   (tense past)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "only") (on {^2 partic agent})))))

(def-test vp-ellipsis-time
  "Peter did on Monday."
  ((cat clause)
   (tense past)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat common) (lex "letter")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))))

(def-test vp-ellipsis-time-only
  "Peter did only on Monday."
  ((cat clause)
   (tense past)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat common) (lex "letter")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))
   (focusing-1 ((lex "only") (on {^2 circum time}) (place adjacent)))))

(def-test vp-ellipsis-time-in-front
  "On Monday, Peter did in the garden."
  ((cat clause)
   (tense past)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat common) (lex "letter")))))
   (circum ((location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))
            (time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))))

(def-test vp-ellipsis-relater
  "However, Peter did."
  ((cat clause)
   (tense past)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat common) (lex "letter")))))
   (relaters ((time ((cat adv) (lex "however")))))))

(def-test vp-ellipsis-yes-no
  "Has Peter?"
  ((cat clause)
   (tense present-perfect)
   (mood yes-no)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat common) (lex "letter")))))))

(def-test vp-ellipsis-yes-no-negative
  "Didn't Peter?"
  ((cat clause)
   (tense past)
   (polarity negative)
   (mood yes-no)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat common) (lex "letter")))))))

(def-test vp-ellipsis-yes-no-be
  "Isn't Peter?"
  ((cat clause)
   (tense present)
   (polarity negative)
   (mood yes-no)
   (verb-phrase-ellipsis yes)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (attribute ((cat ap) (lex "tired")))))))

(def-test vp-ellipsis-who
  "Who did?"
  ((cat clause)
   (tense past)
   (mood wh)
   (scope {^ partic agent})
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common) (animate yes))) (affected ((cat common) (lex "letter")))))))

(def-test vp-ellipsis-who-negative
  "Who didn't?"
  ((cat clause)
   (tense past)
   (polarity negative)
   (mood wh)
   (scope {^ partic agent})
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common) (animate yes))) (affected ((cat common) (lex "letter")))))))

(def-test vp-ellipsis-who-perfect
  "Who has on Monday?"
  ((cat clause)
   (tense present-perfect)
   (mood wh)
   (scope {^ partic agent})
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common) (animate yes))) (affected ((cat common) (lex "letter")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))))

(def-test vp-ellipsis-who-be
  "Who is?"
  ((cat clause)
   (tense present)
   (mood wh)
   (scope {^ partic carrier})
   (verb-phrase-ellipsis yes)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common) (animate yes))) (attribute ((cat ap) (lex "tired")))))))

(def-test vp-ellipsis-who-adverb
  "Who never did?"
  ((cat clause)
   (tense past)
   (mood wh)
   (scope {^ partic agent})
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common) (animate yes))) (affected ((cat common) (lex "letter")))))
   (adverb ((lex "never")))))

(def-test vp-ellipsis-what
  "What did Ruth open and what did Peter?"
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (distinct ~(((cat clause)
                (tense past)
                (mood wh)
                (scope {^ partic affected})
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")))
                         (affected ((cat common) (animate no))))))
               ((cat clause)
                (tense past)
                (mood wh)
                (scope {^ partic affected})
                (verb-phrase-ellipsis yes)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter")))
                         (affected ((cat common) (animate no))))))))))

(def-test vp-ellipsis-when
  "When did Peter?"
  ((cat clause)
   (tense past)
   (mood wh)
   (scope {^ circum time})
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat common) (lex "letter")))))
   (circum ((time ((cat common) (animate no)))))))

(def-test vp-ellipsis-infinitive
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

(def-test vp-ellipsis-infinitive-negative
  "Peter tried not to."
  ((cat clause)
   (tense past)
   (proc ((type mental) (lex "try")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood to-infinitive)
                         (controlled {^ partic agent})
                         (verb-phrase-ellipsis yes)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((index {^4 processor index})))
                                  (affected ((cat common) (lex "letter")))))
                         (polarity negative)))))))

(def-test vp-ellipsis-infinitive-be
  "Peter doesn't want to be."
  ((cat clause)
   (tense present)
   (polarity negative)
   (proc ((type mental) (lex "want")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood to-infinitive)
                         (controlled {^ partic carrier})
                         (verb-phrase-ellipsis yes)
                         (proc ((type ascriptive)))
                         (partic ((carrier ((index {^4 processor index})))
                                  (attribute ((cat ap) (lex "tired")))))))))))

(def-test vp-ellipsis-infinitive-how
  "Peter knows how to."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood wh-infinitive)
                         (controlled {^ partic agent})
                         (scope {^ circum manner})
                         (verb-phrase-ellipsis yes)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((index {^4 processor index})))
                                  (affected ((cat common) (lex "letter")))))
                         (circum ((manner ((cat common) (animate no)))))))))))

(def-test vp-ellipsis-that-clause
  "Peter knows that Ruth did."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood bound-nominal-declarative)
                         (tense past)
                         (verb-phrase-ellipsis yes)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (lex "letter")))))))))))

(def-test vp-ellipsis-who-embedded
  "Peter knows who did."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood wh-nominal)
                         (scope {^ partic agent})
                         (tense past)
                         (verb-phrase-ellipsis yes)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat common) (animate yes)))
                                  (affected ((cat common) (lex "letter")))))))))))

(def-test vp-ellipsis-because
  "Ruth slept because Peter did."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((reason ((cat clause)
                     (tense past)
                     (verb-phrase-ellipsis yes)
                     (proc ((type material) (effective no) (lex "sleep")))
                     (partic ((agent ((cat proper)
                                      (animate yes)
                                      (gender masculine)
                                      (lex "Peter")))))))))))

(def-test vp-ellipsis-relative
  "The letter that Peter didn't."
  ((cat common)
   (lex "letter")
   (qualifier ((cat clause)
               (mood relative)
               (restrictive yes)
               (scope {^ partic affected})
               (tense past)
               (polarity negative)
               (verb-phrase-ellipsis yes)
               (proc ((type material) (lex "open")))
               (partic ((agent ((cat proper)
                                (animate yes)
                                (gender masculine)
                                (lex "Peter")))
                        (affected ((animate no)))))))))

(def-test vp-ellipsis-imperative
  "Don't."
  ((cat clause)
   (mood imperative)
   (polarity negative)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((affected ((cat common) (lex "letter")))))))

(def-test vp-ellipsis-no
  "Peter opened the letter."
  ((cat clause)
   (tense past)
   (verb-phrase-ellipsis no)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat common) (lex "letter")))))))

(def-test vp-ellipsis-refused-object
  "<fail>"
  ((cat clause)
   (tense past)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "only") (on {^2 partic affected})))))

(def-test vp-ellipsis-refused-verb
  "<fail>"
  ((cat clause)
   (tense past)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "even") (on {^2 proc})))))

(def-test vp-ellipsis-refused-participle
  "<fail>"
  ((cat clause)
   (mood present-participle)
   (controlled {^ partic agent})
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat common) (lex "letter")))))))

(def-test vp-ellipsis-no-phenomenon
  "You don't."
  ((cat clause)
   (tense present)
   (polarity negative)
   (verb-phrase-ellipsis yes)
   (proc ((type mental) (lex "think")))
   (partic ((processor ((cat personal-pronoun) (person second)))))))

;; ============================================================
;; TAG QUESTIONS
;; ============================================================
;; (tag yes) in a statement or a command has the opposite polarity, (tag same) the same; (tag ((lex "right"))) is
;; any words.  See code/mood.lisp.  In "<fail>" the tag has no place (in a question, in a clause that is not the main
;; one, before the last conjunct), or it would be negative after a negative clause.

(def-test tag-yes
  "Ruth slept, didn't she?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test tag-same
  "Ruth slept, did she?"
  ((cat clause)
   (tense past)
   (tag same)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test tag-words
  "Ruth slept, right?"
  ((cat clause)
   (tense past)
   (tag ((lex "right")))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test tag-negative
  "Ruth didn't sleep, did she?"
  ((cat clause)
   (tense past)
   (polarity negative)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test tag-negative-words
  "Ruth didn't sleep, right?"
  ((cat clause)
   (tense past)
   (polarity negative)
   (tag ((lex "right")))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test tag-refused-same-negative
  "<fail>"
  ((cat clause)
   (tense past)
   (polarity negative)
   (tag same)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test tag-present
  "Ruth sleeps, doesn't she?"
  ((cat clause)
   (tense present)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test tag-no
  "Ruth slept."
  ((cat clause)
   (tense past)
   (tag no)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test tag-refused-value
  "<fail>"
  ((cat clause)
   (tense past)
   (tag maybe)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test tag-object
  "Ruth opened the letter, didn't she?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tag-perfect
  "Ruth has opened the letter, hasn't she?"
  ((cat clause)
   (tense present-perfect)
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tag-past-perfect
  "Ruth had opened the letter, hadn't she?"
  ((cat clause)
   (tense past-perfect)
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tag-perfect-negative
  "Ruth hasn't opened the letter, has she?"
  ((cat clause)
   (tense present-perfect)
   (polarity negative)
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tag-contracted
  "She's opened the letter, hasn't she?"
  ((cat clause)
   (tense present-perfect)
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (gender feminine)))
            (affected ((cat common) (lex "letter")))))))

(def-test tag-future
  "Ruth will open the letter, won't she?"
  ((cat clause)
   (tense future)
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tag-future-perfect
  "She'll have opened the letter, won't she?"
  ((cat clause)
   (tense future-perfect)
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (gender feminine)))
            (affected ((cat common) (lex "letter")))))))

(def-test tag-progressive
  "Ruth is opening the letter, isn't she?"
  ((cat clause)
   (tense present-progressive)
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tag-past-progressive
  "Ruth was opening the letter, wasn't she?"
  ((cat clause)
   (tense past-progressive)
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tag-perfect-progressive
  "Ruth has been opening the letter, hasn't she?"
  ((cat clause)
   (tense present-perfect-progressive)
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tag-can
  "Ruth can open the letter, can't she?"
  ((cat clause)
   (tense present)
   (epistemic-modality "can")
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tag-cannot
  "Ruth can't open the letter, can she?"
  ((cat clause)
   (tense present)
   (epistemic-modality "can")
   (polarity negative)
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tag-could
  "Ruth could have opened the letter, couldn't she?"
  ((cat clause)
   (tense past)
   (epistemic-modality "could")
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tag-must
  "Ruth must open the letter, must she not?"
  ((cat clause)
   (tense present)
   (deontic-modality "must")
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tag-may
  "Ruth may open the letter, may she not?"
  ((cat clause)
   (tense present)
   (epistemic-modality "may")
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tag-going-to
  "Ruth is going to open the letter, isn't she?"
  ((cat clause)
   (tense present)
   (epistemic-modality "is going to")
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tag-has-to
  "Ruth has to open the letter, doesn't she?"
  ((cat clause)
   (tense present)
   (deontic-modality "has to")
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tag-had-to
  "Ruth had to open the letter, didn't she?"
  ((cat clause)
   (tense present)
   (deontic-modality "had to")
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tag-used-to
  "Ruth used to open the letter, didn't she?"
  ((cat clause)
   (tense present)
   (deontic-modality "used to")
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tag-ought-to
  "Ruth ought to open the letter, shouldn't she?"
  ((cat clause)
   (tense present)
   (deontic-modality "ought to")
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tag-had-better
  "Ruth had better open the letter, hadn't she?"
  ((cat clause)
   (tense present)
   (deontic-modality "had better")
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tag-have-to
  "I have to open the letter, don't I?"
  ((cat clause)
   (tense present)
   (deontic-modality "have to")
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (person first) (number singular)))
            (affected ((cat common) (lex "letter")))))))

(def-test tag-be
  "Ruth is tired, isn't she?"
  ((cat clause)
   (tense present)
   (tag yes)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat ap) (lex "tired")))))))

(def-test tag-be-negative
  "Ruth isn't tired, is she?"
  ((cat clause)
   (tense present)
   (polarity negative)
   (tag yes)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat ap) (lex "tired")))))))

(def-test tag-be-past
  "Ruth was tired, wasn't she?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat ap) (lex "tired")))))))

(def-test tag-be-perfect
  "Ruth has been tired, hasn't she?"
  ((cat clause)
   (tense present-perfect)
   (tag yes)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat ap) (lex "tired")))))))

(def-test tag-i
  "I'm tired, aren't I?"
  ((cat clause)
   (tense present)
   (tag yes)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat personal-pronoun) (person first) (number singular)))
            (attribute ((cat ap) (lex "tired")))))))

(def-test tag-i-negative
  "I'm not tired, am I?"
  ((cat clause)
   (tense present)
   (polarity negative)
   (tag yes)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat personal-pronoun) (person first) (number singular)))
            (attribute ((cat ap) (lex "tired")))))))

(def-test tag-i-formal
  "I am tired, am I not?"
  ((cat clause)
   (tense present)
   (formality formal)
   (tag yes)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat personal-pronoun) (person first) (number singular)))
            (attribute ((cat ap) (lex "tired")))))))

(def-test tag-formal
  "Ruth slept, did she not?"
  ((cat clause)
   (tense past)
   (formality formal)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test tag-you
  "You're tired, aren't you?"
  ((cat clause)
   (tense present)
   (tag yes)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat personal-pronoun) (person second)))
            (attribute ((cat ap) (lex "tired")))))))

(def-test tag-we
  "We slept, didn't we?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat personal-pronoun) (person first) (number plural)))))))

(def-test tag-they
  "They slept, didn't they?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat personal-pronoun) (number plural)))))))

(def-test tag-it
  "It's open, isn't it?"
  ((cat clause)
   (tense present)
   (tag yes)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat personal-pronoun) (gender neuter)))
            (attribute ((cat ap) (lex "open")))))))

(def-test tag-passive
  "The letter was opened by Ruth, wasn't it?"
  ((cat clause)
   (tense past)
   (focus {^ partic affected})
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test tag-passive-nobody
  "The letter was opened by nobody, was it?"
  ((cat clause)
   (tense past)
   (focus {^ partic affected})
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat quantified-pronoun) (lex "nobody")))
            (affected ((cat common) (lex "letter")))))))

(def-test tag-passive-plural
  "The letters have been opened by Ruth, haven't they?"
  ((cat clause)
   (tense present-perfect)
   (focus {^ partic affected})
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (number plural) (lex "letter")))))))

(def-test tag-thing
  "The letter is open, isn't it?"
  ((cat clause)
   (tense present)
   (tag yes)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common) (lex "letter"))) (attribute ((cat ap) (lex "open")))))))

(def-test tag-things
  "The letters are open, aren't they?"
  ((cat clause)
   (tense present)
   (tag yes)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common) (number plural) (lex "letter")))
            (attribute ((cat ap) (lex "open")))))))

(def-test tag-noun
  "The nurse slept, didn't she?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat common) (animate yes) (gender feminine) (lex "nurse")))))))

(def-test tag-nouns
  "The nurses slept, didn't they?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat common)
                    (animate yes)
                    (gender feminine)
                    (lex "nurse")
                    (number plural)))))))

(def-test tag-conjunction
  "Ruth and Peter slept, didn't they?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper)
                    (complex conjunction)
                    (distinct ~(((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))
                                ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter"))))))))))

(def-test tag-conjunction-we
  "Ruth and I slept, didn't we?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat np)
                    (complex conjunction)
                    (distinct ~(((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))
                                ((cat personal-pronoun) (person first) (number singular))))))))))

(def-test tag-disjunction
  "Ruth or Peter slept, didn't they?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper)
                    (complex conjunction)
                    (conjunction ((lex "or")))
                    (distinct ~(((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))
                                ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter"))))))))))

(def-test tag-everyone
  "Everyone slept, didn't they?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat quantified-pronoun) (lex "everyone")))))))

(def-test tag-everyone-be
  "Everyone is tired, aren't they?"
  ((cat clause)
   (tense present)
   (tag yes)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat quantified-pronoun) (lex "everyone")))
            (attribute ((cat ap) (lex "tired")))))))

(def-test tag-nobody
  "Nobody slept, did they?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat quantified-pronoun) (lex "nobody")))))))

(def-test tag-nobody-perfect
  "Nobody has slept, have they?"
  ((cat clause)
   (tense present-perfect)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat quantified-pronoun) (lex "nobody")))))))

(def-test tag-nothing
  "Nothing was opened, was it?"
  ((cat clause)
   (tense past)
   (voice passive)
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((affected ((cat quantified-pronoun) (lex "nothing")))))))

(def-test tag-object-nothing
  "Ruth opened nothing, did she?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat quantified-pronoun) (lex "nothing")))))))

(def-test tag-object-no
  "Ruth opened no letter, did she?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter") (total -) (number singular)))))))

(def-test tag-no-noun
  "No nurse slept, did she?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat common) (animate yes) (gender feminine) (lex "nurse") (total -)))))))

(def-test tag-each
  "Each nurse slept, didn't she?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat common) (animate yes) (gender feminine) (lex "nurse") (total +)))))))

(def-test tag-none-of
  "None of the nurses slept, did they?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat common)
                    (animate yes)
                    (gender feminine)
                    (lex "nurse")
                    (partitive yes)
                    (total -)
                    (number plural)))))))

(def-test tag-few
  "Few nurses slept, did they?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat common)
                    (animate yes)
                    (gender feminine)
                    (lex "nurse")
                    (number plural)
                    (definite no)
                    (exact no)
                    (orientation -)))))))

(def-test tag-a-few
  "A few nurses slept, didn't they?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat common)
                    (animate yes)
                    (gender feminine)
                    (lex "nurse")
                    (number plural)
                    (definite no)
                    (exact no)
                    (orientation +)
                    (degree -)))))))

(def-test tag-two-of
  "Two of the nurses slept, didn't they?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat partitive)
                    (part ((cat common) (definite no) (cardinal ((value 2)))))
                    (part-of ((cat common)
                              (animate yes)
                              (gender feminine)
                              (lex "nurse")
                              (number plural)))))))))

(def-test tag-one-of
  "One of the nurses slept, didn't she?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat partitive)
                    (part ((cat common) (definite no) (cardinal ((value 1)))))
                    (part-of ((cat common)
                              (animate yes)
                              (gender feminine)
                              (lex "nurse")
                              (number plural)))
                    (gender feminine)
                    (animate yes)))))))

(def-test tag-there
  "There was a letter, wasn't there?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type existential)))
   (partic ((located ((cat common) (definite no) (lex "letter")))))))

(def-test tag-there-plural
  "There were two letters, weren't there?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type existential)))
   (partic ((located ((cat common)
                      (definite no)
                      (lex "letter")
                      (number plural)
                      (cardinal ((value 2)))))))))

(def-test tag-there-no
  "There's no letter, is there?"
  ((cat clause)
   (tense present)
   (tag yes)
   (proc ((type existential)))
   (partic ((located ((cat common) (lex "letter") (total -) (number singular)))))))

(def-test tag-this
  "This is a letter, isn't it?"
  ((cat clause)
   (tense present)
   (tag yes)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat demonstrative-pronoun) (distance near)))
            (attribute ((cat common) (definite no) (lex "letter")))))))

(def-test tag-these
  "These are letters, aren't they?"
  ((cat clause)
   (tense present)
   (tag yes)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat demonstrative-pronoun) (distance near) (number plural)))
            (attribute ((cat common) (definite no) (number plural) (lex "letter")))))))

(def-test tag-this-letter
  "This letter is open, isn't it?"
  ((cat clause)
   (tense present)
   (tag yes)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common) (lex "letter") (distance near)))
            (attribute ((cat ap) (lex "open")))))))

(def-test tag-that-clause
  "That Ruth slept is good, isn't it?"
  ((cat clause)
   (tense present)
   (tag yes)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat clause)
                      (mood bound-nominal)
                      (tense past)
                      (proc ((type material) (effective no) (lex "sleep")))
                      (partic ((agent ((cat proper)
                                       (animate yes)
                                       (gender feminine)
                                       (lex "Ruth")))))))
            (attribute ((cat ap) (lex "good")))))))

(def-test tag-rain
  "It rained, didn't it?"
  ((cat clause) (tense past) (tag yes) (proc ((type natural-phenom) (lex "rain")))))

(def-test tag-possessive
  "Ruth has a letter, doesn't she?"
  ((cat clause)
   (tense present)
   (tag yes)
   (proc ((type possessive)))
   (partic ((possessor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (possessed ((cat common) (definite no) (lex "letter")))))))

(def-test tag-never
  "Ruth has never slept, has she?"
  ((cat clause)
   (tense present-perfect)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (adverb ((lex "never")))))

(def-test tag-hardly
  "Ruth hardly slept, did she?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (adverb ((lex "hardly")))))

(def-test tag-rarely
  "Ruth rarely sleeps, does she?"
  ((cat clause)
   (tense present)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (adverb ((lex "rarely")))))

(def-test tag-always
  "Ruth always sleeps, doesn't she?"
  ((cat clause)
   (tense present)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (adverb ((lex "always")))))

(def-test tag-time
  "Ruth slept on Monday, didn't she?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))))

(def-test tag-too
  "Ruth slept too, didn't she?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (focusing-1 ((lex "too") (on {^2 partic agent})))))

(def-test tag-either
  "Ruth didn't sleep either, did she?"
  ((cat clause)
   (tense past)
   (polarity negative)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (focusing-1 ((lex "too") (on {^2 partic agent})))))

(def-test tag-only
  "Only Ruth slept, didn't she?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (focusing-1 ((lex "only") (on {^2 partic agent})))))

(def-test tag-final-adverbial
  "Ruth slept yesterday, didn't she?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (final-adverbial ((cat adv) (lex "yesterday")))))

(def-test tag-addressee
  "Ruth slept, didn't she, Peter?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (addressee ((cat proper) (lex "Peter") (position end)))))

(def-test tag-words-addressee
  "Ruth slept, right, Peter?"
  ((cat clause)
   (tense past)
   (tag ((lex "right")))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (addressee ((cat proper) (lex "Peter") (position end)))))

(def-test tag-addressee-front
  "Peter, Ruth slept, didn't she?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (addressee ((cat proper) (lex "Peter") (position front)))))

(def-test tag-imperative
  "Open the letter, won't you?"
  ((cat clause)
   (mood imperative)
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((affected ((cat common) (lex "letter")))))))

(def-test tag-imperative-same
  "Open the letter, will you?"
  ((cat clause)
   (mood imperative)
   (tag same)
   (proc ((type material) (lex "open")))
   (partic ((affected ((cat common) (lex "letter")))))))

(def-test tag-imperative-words
  "Open the letter, okay?"
  ((cat clause)
   (mood imperative)
   (tag ((lex "okay")))
   (proc ((type material) (lex "open")))
   (partic ((affected ((cat common) (lex "letter")))))))

(def-test tag-imperative-negative
  "Don't open the letter, will you?"
  ((cat clause)
   (mood imperative)
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((affected ((cat common) (lex "letter")))))
   (polarity negative)))

(def-test tag-refused-imperative
  "<fail>"
  ((cat clause)
   (mood imperative)
   (tag same)
   (proc ((type material) (lex "open")))
   (partic ((affected ((cat common) (lex "letter")))))
   (polarity negative)))

(def-test tag-imperative-addressee
  "Open the letter, won't you, Peter?"
  ((cat clause)
   (mood imperative)
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((affected ((cat common) (lex "letter")))))
   (addressee ((cat proper) (lex "Peter") (position end)))))

(def-test tag-imperative-formal
  "Open the letter, will you not?"
  ((cat clause)
   (mood imperative)
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((affected ((cat common) (lex "letter")))))
   (formality formal)))

(def-test tag-ellipsis
  "Peter did, didn't he?"
  ((cat clause)
   (tense past)
   (tag yes)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))))

(def-test tag-ellipsis-too
  "Peter did too, didn't he?"
  ((cat clause)
   (tense past)
   (tag yes)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
   (focusing-1 ((lex "too") (on {^2 partic agent})))))

(def-test tag-ellipsis-negative
  "Peter doesn't, does he?"
  ((cat clause)
   (tense present)
   (polarity negative)
   (tag yes)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))))

(def-test tag-insistence
  "Ruth did sleep, didn't she?"
  ((cat clause)
   (tense past)
   (insistence yes)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test tag-last-conjunct
  "Ruth slept and Peter did too, didn't he?"
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))))))
               ((cat clause)
                (tense past)
                (tag yes)
                (verb-phrase-ellipsis yes)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter")))))
                (focusing-1 ((lex "too") (on {^2 partic agent}))))))))

(def-test tag-same-subject
  "Ruth opened the letter and closed the door, didn't she?"
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept ruth)))))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (tense past)
                (tag yes)
                (proc ((type material) (lex "close")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept ruth)))))
                         (affected ((cat common) (lex "door"))))))))))

(def-test tag-three-clauses
  "Ruth slept, opened the letter and closed the door, didn't she?"
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept ruth))))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept ruth)))))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (tense past)
                (tag yes)
                (proc ((type material) (lex "close")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept ruth)))))
                         (affected ((cat common) (lex "door"))))))))))

(def-test tag-refused-first-conjunct
  "<fail>"
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (distinct ~(((cat clause)
                (tense past)
                (tag yes)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter"))))))))))

(def-test tag-refused-conjunction
  "<fail>"
  ((cat clause)
   (tag yes)
   (complex conjunction)
   (conjunction ((lex "and")))
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter"))))))))))

(def-test tag-refused-question
  "<fail>"
  ((cat clause)
   (tense past)
   (mood yes-no)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test tag-refused-embedded
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type mental) (lex "say")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood bound-nominal-declarative)
                         (tense past)
                         (tag yes)
                         (proc ((type material) (effective no) (lex "sleep")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))))))))))

(def-test tag-refused-relative
  "<fail>"
  ((cat common)
   (lex "nurse")
   (animate yes)
   (qualifier ((cat clause)
               (mood relative)
               (scope {^ partic agent})
               (tense past)
               (tag yes)
               (proc ((type material) (effective no) (lex "sleep")))
               (partic ((agent ((cat common) (animate yes)))))))))

(def-test tag-quoted
  "Peter said, ``Ruth slept, didn't she?''"
  ((cat clause)
   (tense past)
   (proc ((type mental) (lex "say")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (quoted yes)
                         (tense past)
                         (tag yes)
                         (proc ((type material) (effective no) (lex "sleep")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))))))))))

(def-test tag-quoted-front
  "``Ruth slept, didn't she?'' Peter asked."
  ((cat clause)
   (tense past)
   (proc ((type mental) (lex "ask")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (quoted yes)
                         (position front)
                         (tense past)
                         (tag yes)
                         (proc ((type material) (effective no) (lex "sleep")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))))))))))

(def-test tag-quoted-verb-fronted
  "``Ruth slept, didn't she?'' asked Peter."
  ((cat clause)
   (tense past)
   (proc ((type mental) (lex "ask")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (quoted yes)
                         (position front)
                         (tense past)
                         (tag yes)
                         (proc ((type material) (effective no) (lex "sleep")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))))))))
   (verb-fronted yes)))

(def-test tag-response
  "Yes, Ruth slept, didn't she?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (response ((lex "yes")))))

(def-test tag-because
  "Ruth slept because Peter slept, didn't she?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((reason ((cat clause)
                     (tense past)
                     (proc ((type material) (effective no) (lex "sleep")))
                     (partic ((agent ((cat proper)
                                      (animate yes)
                                      (gender masculine)
                                      (lex "Peter")))))))))))

(def-test tag-neither-nor
  "Neither Ruth nor Peter slept, did they?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper)
                    (complex conjunction)
                    (pre-conj ((lex "neither")))
                    (conjunction ((lex "nor")))
                    (distinct ~(((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))
                                ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter"))))))))))

(def-test tag-locative
  "The letter is on the table, isn't it?"
  ((cat clause)
   (tense present)
   (tag yes)
   (proc ((type locative)))
   (partic ((located ((cat common) (lex "letter")))
            (location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))))

(def-test tag-infinitive
  "To open the letter is good, isn't it?"
  ((cat clause)
   (tense present)
   (tag yes)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat clause)
                      (mood infinitive)
                      (proc ((type material) (lex "open")))
                      (partic ((affected ((cat common) (lex "letter")))))))
            (attribute ((cat ap) (lex "good")))))))

(def-test tag-recipient
  "Ruth gave Sam a letter, didn't she?"
  ((cat clause)
   (tense past)
   (tag yes)
   (dative-move yes)
   (proc ((type composite) (relation-type possessive) (lex "give")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat proper) (lex "Sam")))
            (possessor {^ affected})
            (possessed ((cat common) (definite no) (lex "letter")))))))

(def-test tag-apposition
  "Ruth, my sister, slept, didn't she?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat np)
                    (complex apposition)
                    (restrictive no)
                    (distinct ~(((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))
                                ((cat common)
                                 (lex "sister")
                                 (possessor ((cat personal-pronoun) (person first))))))))))))

(def-test tag-no-longer
  "Ruth no longer sleeps, does she?"
  ((cat clause)
   (tense present)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (adverb ((lex "no longer")))))

(def-test tag-after-quotation
  "``The letter is open,'' said Peter, didn't he?"
  ((cat clause)
   (tense past)
   (proc ((type mental) (lex "say")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (quoted yes)
                         (position front)
                         (tense present)
                         (proc ((type ascriptive)))
                         (partic ((carrier ((cat common) (lex "letter")))
                                  (attribute ((cat ap) (lex "open")))))))))
   (verb-fronted yes)
   (tag yes)))

(def-test tag-wants
  "Ruth wants to sleep, doesn't she?"
  ((cat clause)
   (tense present)
   (tag yes)
   (proc ((type mental) (lex "want")))
   (partic ((processor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (phenomenon ((cat clause)
                         (mood to-infinitive)
                         (controlled {^ partic agent})
                         (proc ((type material) (effective no) (lex "sleep")))
                         (partic ((agent ((index {^4 processor index})))))))))))

;; ============================================================
;; CLEFTS
;; ============================================================
;; (cleft ((on {^2 partic agent}))) moves a phrase of the clause to the front: It was Ruth who opened the letter.  With
;; (type wh): What Ruth opened was the letter.  The tense, polarity and modality in cleft are those of It was.
;; See code/cleft.lisp.  In "<fail>" the phrase or the clause cannot have a cleft.

(def-test cleft-instrument
  "It was with a key that Ruth opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 pred-modif instrument})))
   (pred-modif ((instrument ((cat pp)
                             (prep ((lex "with")))
                             (np ((cat common) (definite no) (lex "key")))))))))

(def-test cleft-i-index
  "It's me who opens the letter."
  ((cat clause)
   (tense present)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (index ((person first) (number singular)))))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))))

(def-test cleft-we-index
  "It's us who open the letter."
  ((cat clause)
   (tense present)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (index ((person first) (number plural)))))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))))

(def-test cleft-agent
  "It was Ruth who opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))))

(def-test cleft-affected
  "It was the letter that Ruth opened."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic affected})))))

(def-test cleft-time
  "It was on Monday that Ruth opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 circum time})))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))))

(def-test cleft-present-past
  "It's me who opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (person first) (number singular)))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent}) (tense present)))))

(def-test cleft-me
  "It was me who opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (person first) (number singular)))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))))

(def-test cleft-i-formal
  "It was I who opened the letter."
  ((cat clause)
   (tense past)
   (formality formal)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (person first) (number singular)))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))))

(def-test cleft-me-present
  "It's me who opens the letter."
  ((cat clause)
   (tense present)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (person first) (number singular)))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))))

(def-test cleft-i-formal-present
  "It is I who open the letter."
  ((cat clause)
   (tense present)
   (formality formal)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (person first) (number singular)))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))))

(def-test cleft-me-be
  "It's me who's tired."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat personal-pronoun) (person first) (number singular)))
            (attribute ((cat ap) (lex "tired")))))
   (cleft ((on {^2 partic carrier})))))

(def-test cleft-i-am
  "It is I who am tired."
  ((cat clause)
   (tense present)
   (formality formal)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat personal-pronoun) (person first) (number singular)))
            (attribute ((cat ap) (lex "tired")))))
   (cleft ((on {^2 partic carrier})))))

(def-test cleft-you
  "It's you who are tired."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat personal-pronoun) (person second)))
            (attribute ((cat ap) (lex "tired")))))
   (cleft ((on {^2 partic carrier})))))

(def-test cleft-us
  "It's us who are tired."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat personal-pronoun) (person first) (number plural)))
            (attribute ((cat ap) (lex "tired")))))
   (cleft ((on {^2 partic carrier})))))

(def-test cleft-be
  "It's Ruth who's tired."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat ap) (lex "tired")))))
   (cleft ((on {^2 partic carrier})))))

(def-test cleft-present
  "It's Ruth who opens the letter."
  ((cat clause)
   (tense present)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))))

(def-test cleft-present-perfect
  "It's Ruth who's opened the letter."
  ((cat clause)
   (tense present-perfect)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))))

(def-test cleft-future
  "It's Ruth who'll open the letter."
  ((cat clause)
   (tense future)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))))

(def-test cleft-past-perfect
  "It was Ruth who'd opened the letter."
  ((cat clause)
   (tense past-perfect)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))))

(def-test cleft-past-progressive
  "It was Ruth who was opening the letter."
  ((cat clause)
   (tense past-progressive)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))))

(def-test cleft-modal
  "It's Ruth who must have opened the letter."
  ((cat clause)
   (tense past)
   (epistemic-modality "must")
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))))

(def-test cleft-its-modal
  "It must have been Ruth who opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent}) (tense past) (epistemic-modality "must")))))

(def-test cleft-its-future
  "It'll be Ruth who opens the letter."
  ((cat clause)
   (tense present)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent}) (tense future)))))

(def-test cleft-clause-negative
  "It was Ruth who didn't open the letter."
  ((cat clause)
   (tense past)
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))))

(def-test cleft-negative
  "It wasn't Ruth who opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent}) (polarity negative)))))

(def-test cleft-negative-formal
  "It was not Ruth who opened the letter."
  ((cat clause)
   (tense past)
   (formality formal)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent}) (polarity negative)))))

(def-test cleft-question
  "Was it Ruth who opened the letter?"
  ((cat clause)
   (tense past)
   (mood yes-no)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))))

(def-test cleft-question-negative
  "Wasn't it Ruth who opened the letter?"
  ((cat clause)
   (tense past)
   (mood yes-no)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent}) (polarity negative)))))

(def-test cleft-question-present
  "Is it the letter that Ruth opens?"
  ((cat clause)
   (tense present)
   (mood yes-no)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic affected})))))

(def-test cleft-question-clause-negative
  "Was it Ruth who didn't open the letter?"
  ((cat clause)
   (tense past)
   (mood yes-no)
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))))

(def-test cleft-passive
  "It was the letter that was opened by Ruth."
  ((cat clause)
   (tense past)
   (focus {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic affected})))))

(def-test cleft-passive-by
  "It was by Ruth that the letter was opened."
  ((cat clause)
   (tense past)
   (focus {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))))

(def-test cleft-passive-plural
  "It was the letters that were opened by Ruth."
  ((cat clause)
   (tense past)
   (focus {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (number plural) (lex "letter")))))
   (cleft ((on {^2 partic affected})))))

(def-test cleft-location
  "It was in the garden that Ruth slept."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (cleft ((on {^2 circum location})))
   (circum ((location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))))))

(def-test cleft-time-location
  "It was on Monday that Ruth slept in the garden."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (cleft ((on {^2 circum time})))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))))))

(def-test cleft-location-time
  "It was in the garden that Ruth slept on Monday."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (cleft ((on {^2 circum location})))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))))))

(def-test cleft-subject-circum
  "It was Ruth who slept in the garden on Monday."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (cleft ((on {^2 partic agent})))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))))))

(def-test cleft-time-np
  "It was on Monday that Ruth slept."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (cleft ((on {^2 circum time np})))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))))

(def-test cleft-reason
  "It was because the letter was open that Ruth slept."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (cleft ((on {^2 circum reason})))
   (circum ((reason ((cat clause)
                     (mood bound-adverbial)
                     (tense past)
                     (binder ((lex "because")))
                     (proc ((type ascriptive)))
                     (partic ((carrier ((cat common) (lex "letter")))
                              (attribute ((cat ap) (lex "open")))))))))))

(def-test cleft-time-adverb
  "It was yesterday that Ruth slept."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (cleft ((on {^2 circum time})))
   (circum ((time ((cat adv) (lex "yesterday")))))))

(def-test cleft-recipient-to
  "It was to Sam that Ruth gave the letter."
  ((cat clause)
   (tense past)
   (cleft ((on {^2 partic affected})))
   (dative-move no)
   (proc ((type composite) (relation-type possessive) (lex "give")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat proper) (animate yes) (lex "Sam")))
            (possessor {^ affected})
            (possessed ((cat common) (lex "letter")))))))

(def-test cleft-possessed
  "It was the letter that Ruth gave Sam."
  ((cat clause)
   (tense past)
   (cleft ((on {^2 partic possessed})))
   (dative-move yes)
   (proc ((type composite) (relation-type possessive) (lex "give")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat proper) (animate yes) (lex "Sam")))
            (possessor {^ affected})
            (possessed ((cat common) (lex "letter")))))))

(def-test cleft-giver
  "It was Ruth who gave Sam the letter."
  ((cat clause)
   (tense past)
   (cleft ((on {^2 partic agent})))
   (dative-move yes)
   (proc ((type composite) (relation-type possessive) (lex "give")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat proper) (animate yes) (lex "Sam")))
            (possessor {^ affected})
            (possessed ((cat common) (lex "letter")))))))

(def-test cleft-recipient-default
  "It was to Sam that Ruth gave the letter."
  ((cat clause)
   (tense past)
   (cleft ((on {^2 partic affected})))
   (proc ((type composite) (relation-type possessive) (lex "give")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat proper) (animate yes) (lex "Sam")))
            (possessor {^ affected})
            (possessed ((cat common) (lex "letter")))))))

(def-test cleft-recipient
  "It was Sam that Ruth gave the letter."
  ((cat clause)
   (tense past)
   (cleft ((on {^2 partic affected})))
   (dative-move yes)
   (proc ((type composite) (relation-type possessive) (lex "give")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat proper) (animate yes) (lex "Sam")))
            (possessor {^ affected})
            (possessed ((cat common) (lex "letter")))))))

(def-test cleft-conjunction
  "It was Ruth and Peter who opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper)
                    (complex conjunction)
                    (distinct ~(((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))
                                ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter"))))))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))))

(def-test cleft-noun
  "It was the nurse who opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common) (animate yes) (gender feminine) (lex "nurse")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))))

(def-test cleft-person-object
  "It was Ruth that Peter saw."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "see")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (cleft ((on {^2 partic affected})))))

(def-test cleft-me-object
  "It was me that Peter saw."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "see")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat personal-pronoun) (person first) (number singular)))))
   (cleft ((on {^2 partic affected})))))

(def-test cleft-thing-subject
  "It was the letter that surprised Ruth."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "surprise")))
   (partic ((agent ((cat common) (lex "letter")))
            (affected ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (cleft ((on {^2 partic agent})))))

(def-test cleft-cardinal
  "It was three nurses who opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common)
                    (animate yes)
                    (gender feminine)
                    (lex "nurse")
                    (definite no)
                    (number plural)
                    (cardinal ((value 3)))))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))))

(def-test cleft-with-relative
  "It was the letter that Peter sent that Ruth opened."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common)
                       (lex "letter")
                       (qualifier ((cat clause)
                                   (mood relative)
                                   (restrictive yes)
                                   (tense past)
                                   (scope {^ partic affected})
                                   (proc ((type material) (lex "send")))
                                   (partic ((agent ((cat proper)
                                                    (animate yes)
                                                    (gender masculine)
                                                    (lex "Peter")))
                                            (affected ((cat common)))))))))))
   (cleft ((on {^2 partic affected})))))

(def-test cleft-attribute-noun
  "It was a nurse that Ruth became."
  ((cat clause)
   (tense past)
   (cleft ((on {^2 partic attribute})))
   (proc ((type ascriptive) (lex "become")))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat common) (animate yes) (definite no) (lex "nurse")))))))

(def-test cleft-infinitive-object
  "It's the letter that Ruth wants to open."
  ((cat clause)
   (tense present)
   (cleft ((on {^2 partic phenomenon partic affected})))
   (proc ((type mental) (lex "want")))
   (partic ((processor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (phenomenon ((cat clause)
                         (mood to-infinitive)
                         (controlled {^ partic agent})
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((index {^4 processor index})))
                                  (affected ((cat common) (lex "letter")))))))))))

(def-test cleft-infinitive-main
  "It's Ruth who wants to open the letter."
  ((cat clause)
   (tense present)
   (cleft ((on {^2 partic processor})))
   (proc ((type mental) (lex "want")))
   (partic ((processor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (phenomenon ((cat clause)
                         (mood to-infinitive)
                         (controlled {^ partic agent})
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((index {^4 processor index})))
                                  (affected ((cat common) (lex "letter")))))))))))

(def-test cleft-only-agent
  "It was only Ruth who opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))
   (focusing-1 ((lex "only") (on {^2 partic agent})))))

(def-test cleft-only-affected
  "It was only the letter that Ruth opened."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic affected})))
   (focusing-1 ((lex "only") (on {^2 partic affected})))))

(def-test cleft-negative-only
  "It wasn't only Ruth who opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent}) (polarity negative)))
   (focusing-1 ((lex "only") (on {^2 partic agent})))))

(def-test cleft-only-time
  "It was only on Monday that Ruth slept."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (cleft ((on {^2 circum time})))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))
   (focusing-1 ((lex "only") (on {^2 circum time})))))

(def-test cleft-only-below
  "It was Ruth who only opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))
   (focusing-1 ((lex "only") (on {^2 partic affected})))))

(def-test cleft-too
  "It was Ruth who opened the letter too."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))
   (focusing-1 ((lex "too") (on {^2 partic affected})))))

(def-test cleft-even
  "It was even Ruth who slept."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (cleft ((on {^2 partic agent})))
   (focusing-1 ((lex "even") (on {^2 partic agent})))))

(def-test cleft-also
  "It was also Ruth who slept."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (cleft ((on {^2 partic agent})))
   (focusing-1 ((lex "also") (on {^2 partic agent})))))

(def-test cleft-tag
  "It was Ruth who opened the letter, wasn't it?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))))

(def-test cleft-tag-negative
  "It wasn't Ruth who opened the letter, was it?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent}) (polarity negative)))))

(def-test cleft-tag-clause-negative
  "It was Ruth who didn't open the letter, wasn't it?"
  ((cat clause)
   (tense past)
   (tag yes)
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))))

(def-test cleft-tag-me
  "It's me who opens the letter, isn't it?"
  ((cat clause)
   (tense present)
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (person first) (number singular)))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))))

(def-test cleft-tag-words
  "It was Ruth who opened the letter, right?"
  ((cat clause)
   (tense past)
   (tag ((lex "right")))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))))

(def-test cleft-embedded
  "Peter knows that it was Ruth who opened the letter."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood bound-nominal-declarative)
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (lex "letter")))))
                         (cleft ((on {^2 partic agent})))))))))

(def-test cleft-embedded-no-binder
  "Peter knows it was Ruth who opened the letter."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood bound-nominal-declarative)
                         (binder ((lex "")))
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (lex "letter")))))
                         (cleft ((on {^2 partic agent})))))))))

(def-test cleft-embedded-whether
  "Peter knows whether it was Ruth who opened the letter."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood bound-nominal-declarative)
                         (binder ((lex "whether")))
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (lex "letter")))))
                         (cleft ((on {^2 partic agent})))))))))

(def-test cleft-embedded-no-mood
  "Peter knows that it was Ruth who opened the letter."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (lex "letter")))))
                         (cleft ((on {^2 partic agent})))))))))

(def-test cleft-conjoined
  "It was Ruth who opened the letter and it was Peter who closed the door."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")))
                         (affected ((cat common) (lex "letter")))))
                (cleft ((on {^2 partic agent}))))
               ((cat clause)
                (tense past)
                (proc ((type material) (lex "close")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter")))
                         (affected ((cat common) (lex "door")))))
                (cleft ((on {^2 partic agent}))))))))

(def-test cleft-ellipsis
  "It was Ruth who did."
  ((cat clause)
   (tense past)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))))

(def-test cleft-ellipsis-negative
  "It wasn't Ruth who did."
  ((cat clause)
   (tense past)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent}) (polarity negative)))))

(def-test cleft-ellipsis-question
  "Was it Ruth who did?"
  ((cat clause)
   (tense past)
   (mood yes-no)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))))

(def-test cleft-relater
  "However, it was Ruth who opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))
   (relaters ((time ((cat adv) (lex "however")))))))

(def-test cleft-response
  "Yes, it was Ruth who opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))
   (response ((lex "yes")))))

(def-test cleft-front-adverbial
  "On Monday, it was Ruth who opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))
   (front-adverbial-1 {^ circum time})
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))))

(def-test cleft-never
  "It was Ruth who never opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))
   (adverb ((lex "never")))))

(def-test cleft-addressee
  "It was Ruth who opened the letter, Peter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))
   (addressee ((cat proper) (lex "Peter") (position end)))))

(def-test cleft-quoted
  "Peter said, ``It was Ruth who opened the letter.''"
  ((cat clause)
   (tense past)
   (proc ((type mental) (lex "say")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (quoted yes)
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (lex "letter")))))
                         (cleft ((on {^2 partic agent})))))))))

(def-test cleft-quoted-question
  "``Was it Ruth who opened the letter?'' asked Peter."
  ((cat clause)
   (tense past)
   (proc ((type mental) (lex "ask")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (quoted yes)
                         (position front)
                         (tense past)
                         (mood yes-no)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (lex "letter")))))
                         (cleft ((on {^2 partic agent})))))))
   (verb-fronted yes)))

(def-test cleft-agentless
  "It was Ruth who was given the letter."
  ((cat clause)
   (tense past)
   (cleft ((on {^2 partic affected})))
   (focus {^ partic affected})
   (agentless yes)
   (proc ((type composite) (relation-type possessive) (lex "give")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat proper) (animate yes) (lex "Ruth")))
            (possessor {^ affected})
            (possessed ((cat common) (lex "letter")))))))

(def-test cleft-accompaniment
  "It was with Sam that Ruth slept."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (cleft ((on {^2 circum accompaniment})))
   (circum ((accompaniment ((cat pp)
                            (prep ((lex "with")))
                            (np ((cat proper) (animate yes) (lex "Sam")))))))))

(def-test cleft-reason-present
  "It's because Peter slept that Ruth is tired."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat ap) (lex "tired")))))
   (cleft ((on {^2 circum reason})))
   (circum ((reason ((cat clause)
                     (mood bound-adverbial)
                     (tense past)
                     (binder ((lex "because")))
                     (proc ((type material) (effective no) (lex "sleep")))
                     (partic ((agent ((cat proper)
                                      (animate yes)
                                      (gender masculine)
                                      (lex "Peter")))))))))))

(def-test cleft-question-be
  "Is it Ruth who's tired?"
  ((cat clause)
   (tense present)
   (mood yes-no)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat ap) (lex "tired")))))
   (cleft ((on {^2 partic carrier})))))

(def-test cleft-negative-be
  "It isn't Ruth who's tired."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat ap) (lex "tired")))))
   (cleft ((on {^2 partic carrier}) (polarity negative)))))

(def-test cleft-question-negative-be
  "Isn't it Ruth who's tired?"
  ((cat clause)
   (tense present)
   (mood yes-no)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat ap) (lex "tired")))))
   (cleft ((on {^2 partic carrier}) (polarity negative)))))

(def-test cleft-she-formal
  "It was she who opened the letter."
  ((cat clause)
   (tense past)
   (formality formal)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (gender feminine)))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))))

(def-test cleft-her
  "It was her who opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (gender feminine)))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))))

(def-test cleft-him
  "It was him that Ruth saw."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "see")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat personal-pronoun) (gender masculine)))))
   (cleft ((on {^2 partic affected})))))

(def-test cleft-him-formal
  "It was him that Ruth saw."
  ((cat clause)
   (tense past)
   (formality formal)
   (proc ((type material) (lex "see")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat personal-pronoun) (gender masculine)))))
   (cleft ((on {^2 partic affected})))))

(def-test cleft-them
  "It was them who opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (animate yes) (number plural)))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))))

(def-test cleft-this
  "It was this that Ruth opened."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat demonstrative-pronoun) (distance near)))))
   (cleft ((on {^2 partic affected})))))

(def-test cleft-shared-index
  "It was her that Ruth saw."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "see")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat personal-pronoun) (index {^2 agent index})))))
   (cleft ((on {^2 partic affected})))))

(def-test cleft-participle
  "It was opening the letter that surprised Ruth."
  ((cat clause)
   (tense past)
   (cleft ((on {^2 partic agent})))
   (proc ((type material) (lex "surprise")))
   (partic ((agent ((cat clause)
                    (mood present-participle)
                    (controlled {^ partic agent})
                    (proc ((type material) (lex "open")))
                    (partic ((agent ((index {^4 affected index})))
                             (affected ((cat common) (lex "letter")))))))
            (affected ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test cleft-possessive
  "It was his letter that Peter opened."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat common)
                       (lex "letter")
                       (possessor ((cat personal-pronoun) (index {^3 agent index})))))))
   (cleft ((on {^2 partic affected})))))

(def-test cleft-wh-that-clause
  "What surprised Ruth was that Peter slept."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "surprise")))
   (partic ((agent ((cat clause)
                    (mood bound-nominal-declarative)
                    (tense past)
                    (proc ((type material) (effective no) (lex "sleep")))
                    (partic ((agent ((cat proper)
                                     (animate yes)
                                     (gender masculine)
                                     (lex "Peter")))))))
            (affected ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (cleft ((on {^2 partic agent}) (type wh)))))

(def-test cleft-wh
  "What Ruth opened was the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic affected}) (type wh)))))

(def-test cleft-passive-recipient
  "It was Sam who was given the letter by Ruth."
  ((cat clause)
   (tense past)
   (cleft ((on {^2 partic affected})))
   (focus {^ partic affected})
   (proc ((type composite) (relation-type possessive) (lex "give")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat proper) (animate yes) (lex "Sam")))
            (possessor {^ affected})
            (possessed ((cat common) (lex "letter")))))))

(def-test cleft-long-distance
  "It was the letter that Peter knows that Ruth opened."
  ((cat clause)
   (tense present)
   (cleft ((on {^2 partic phenomenon partic affected}) (tense past)))
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (lex "letter")))))))))))

(def-test cleft-wh-progressive
  "What Ruth is opening is the letter."
  ((cat clause)
   (tense present-progressive)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic affected}) (type wh)))))

(def-test cleft-wh-clause-negative
  "What Ruth didn't open was the letter."
  ((cat clause)
   (tense past)
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic affected}) (type wh)))))

(def-test cleft-wh-negative
  "What Ruth opened wasn't the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic affected}) (type wh) (polarity negative)))))

(def-test cleft-wh-subject
  "What surprised Ruth was the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "surprise")))
   (partic ((agent ((cat common) (lex "letter")))
            (affected ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (cleft ((on {^2 partic agent}) (type wh)))))

(def-test cleft-wh-plural
  "What's open is the letters."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common) (number plural) (lex "letter")))
            (attribute ((cat ap) (lex "open")))))
   (cleft ((on {^2 partic carrier}) (type wh)))))

(def-test cleft-wh-time
  "When Ruth slept was on Monday."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (cleft ((on {^2 circum time}) (type wh)))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))))

(def-test cleft-wh-location
  "Where Ruth slept was in the garden."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (cleft ((on {^2 circum location}) (type wh)))
   (circum ((location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))))))

(def-test cleft-wh-infinitive
  "What Ruth wants is to open the letter."
  ((cat clause)
   (tense present)
   (cleft ((on {^2 partic phenomenon}) (type wh)))
   (proc ((type mental) (lex "want")))
   (partic ((processor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (phenomenon ((cat clause)
                         (mood to-infinitive)
                         (controlled {^ partic agent})
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((index {^4 processor index})))
                                  (affected ((cat common) (lex "letter")))))))))))

(def-test cleft-wh-know
  "What Peter knows is that Ruth slept."
  ((cat clause)
   (tense present)
   (cleft ((on {^2 partic phenomenon}) (type wh)))
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (proc ((type material) (effective no) (lex "sleep")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))))))))))

(def-test cleft-wh-circum
  "What Ruth opened on Monday was the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic affected}) (type wh)))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))))

(def-test cleft-wh-embedded
  "Peter knows that what Ruth opened was the letter."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (lex "letter")))))
                         (cleft ((on {^2 partic affected}) (type wh)))))))))

(def-test cleft-wh-tag
  "What Ruth opened was the letter, wasn't it?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic affected}) (type wh)))))

(def-test cleft-wh-possessed
  "What Ruth gave Sam was the letter."
  ((cat clause)
   (tense past)
   (cleft ((on {^2 partic possessed}) (type wh)))
   (dative-move yes)
   (proc ((type composite) (relation-type possessive) (lex "give")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat proper) (animate yes) (lex "Sam")))
            (possessor {^ affected})
            (possessed ((cat common) (lex "letter")))))))

(def-test cleft-wh-passive
  "What was opened by Ruth was the letter."
  ((cat clause)
   (tense past)
   (focus {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic affected}) (type wh)))))

(def-test cleft-wh-future
  "What Ruth will open is the letter."
  ((cat clause)
   (tense future)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic affected}) (type wh)))))

(def-test cleft-subject-progressive
  "It was Ruth who was sleeping."
  ((cat clause)
   (tense past-progressive)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (cleft ((on {^2 partic agent})))))

(def-test cleft-refused-wh-person
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent}) (type wh)))))

(def-test cleft-refused-wh-question
  "<fail>"
  ((cat clause)
   (tense past)
   (mood yes-no)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic affected}) (type wh)))))

(def-test cleft-refused-no-on
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((type it)))))

(def-test cleft-refused-yes
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft yes)))

(def-test cleft-refused-unknown-feature
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent}) (tens past)))))

(def-test cleft-refused-describer
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter") (describer ((lex "old")))))))
   (cleft ((on {^2 partic affected describer})))))

(def-test cleft-refused-it
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat personal-pronoun) (gender neuter)))))
   (cleft ((on {^2 partic affected})))))

(def-test cleft-refused-it-default
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat personal-pronoun)))))
   (cleft ((on {^2 partic affected})))))

(def-test cleft-refused-wh-it
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat personal-pronoun) (gender neuter)))))
   (cleft ((on {^2 partic affected}) (type wh)))))

(def-test cleft-refused-no-cat
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((lex "tired")))))
   (cleft ((on {^2 partic attribute})))))

(def-test cleft-refused-since
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (cleft ((on {^2 circum reason})))
   (circum ((reason ((cat clause)
                     (mood bound-adverbial)
                     (tense past)
                     (binder ((lex "since")))
                     (proc ((type ascriptive)))
                     (partic ((carrier ((cat common) (lex "letter")))
                              (attribute ((cat ap) (lex "open")))))))))))

(def-test cleft-refused-front
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (cleft ((on {^2 circum time})))
   (circum ((time ((position front)
                   (cat pp)
                   (prep ((lex "on")))
                   (np ((cat proper) (lex "Monday")))))))))

(def-test cleft-refused-missing
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic addressee})))))

(def-test cleft-refused-possessor
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common)
                       (lex "letter")
                       (possessor ((cat proper)
                                   (animate yes)
                                   (gender masculine)
                                   (lex "Peter")))))))
   (cleft ((on {^2 partic affected possessor})))))

(def-test cleft-refused-verb
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 proc})))))

(def-test cleft-refused-adjective
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat ap) (lex "tired")))))
   (cleft ((on {^2 partic attribute})))))

(def-test cleft-refused-infinitive
  "<fail>"
  ((cat clause)
   (tense present)
   (cleft ((on {^2 partic phenomenon})))
   (proc ((type mental) (lex "want")))
   (partic ((processor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (phenomenon ((cat clause)
                         (mood to-infinitive)
                         (controlled {^ partic agent})
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((index {^4 processor index})))
                                  (affected ((cat common) (lex "letter")))))))))))

(def-test cleft-refused-controlled
  "<fail>"
  ((cat clause)
   (tense present)
   (cleft ((on {^2 partic phenomenon partic agent})))
   (proc ((type mental) (lex "want")))
   (partic ((processor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (phenomenon ((cat clause)
                         (mood to-infinitive)
                         (controlled {^ partic agent})
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((index {^4 processor index})))
                                  (affected ((cat common) (lex "letter")))))))))))

(def-test cleft-refused-subject-below
  "<fail>"
  ((cat clause)
   (tense present)
   (cleft ((on {^2 partic phenomenon partic agent})))
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (proc ((type material) (effective no) (lex "sleep")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))))))))))

(def-test cleft-refused-imperative
  "<fail>"
  ((cat clause)
   (mood imperative)
   (proc ((type material) (lex "open")))
   (partic ((affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic affected})))))

(def-test cleft-refused-question
  "<fail>"
  ((cat clause)
   (tense past)
   (mood wh)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (animate no)))))
   (cleft ((on {^2 partic agent})))))

(def-test cleft-refused-agentless
  "<fail>"
  ((cat clause)
   (tense past)
   (focus {^ partic affected})
   (agentless yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))))

(def-test cleft-refused-conjunction
  "<fail>"
  ((cat clause)
   (cleft ((on {^2 distinct ~1 partic agent})))
   (complex conjunction)
   (conjunction ((lex "and")))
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
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter")))
                         (affected ((cat common) (lex "letter"))))))))))

(def-test cleft-refused-existential
  "<fail>"
  ((cat clause)
   (tense past)
   (cleft ((on {^2 partic located})))
   (proc ((type existential)))
   (partic ((located ((cat common) (definite no) (lex "letter")))))))

(def-test cleft-refused-relative
  "<fail>"
  ((cat common)
   (lex "nurse")
   (animate yes)
   (qualifier ((cat clause)
               (mood relative)
               (scope {^ partic agent})
               (tense past)
               (proc ((type material) (effective no) (lex "sleep")))
               (partic ((agent ((cat common) (animate yes)))))
               (cleft ((on {^2 partic agent})))))))

(def-test cleft-refused-conjunct
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper)
                    (complex conjunction)
                    (distinct ~(((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))
                                ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter"))))))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent distinct ~1})))))

(def-test cleft-refused-polarity
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent}) (polarity maybe)))))

(def-test cleft-none
  "Ruth opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft none)))

(def-test cleft-no
  "Ruth opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft no)))

(def-test cleft-condition
  "If it was Ruth who opened the letter, Peter is tired."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (attribute ((cat ap) (lex "tired")))))
   (circum ((condition ((cat clause)
                        (mood bound-adverbial)
                        (position front)
                        (tense past)
                        (proc ((type material) (lex "open")))
                        (partic ((agent ((cat proper)
                                         (animate yes)
                                         (gender feminine)
                                         (lex "Ruth")))
                                 (affected ((cat common) (lex "letter")))))
                        (cleft ((on {^2 partic agent})))))))))

(def-test cleft-in-reason
  "Peter is tired because it was Ruth who opened the letter."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (attribute ((cat ap) (lex "tired")))))
   (circum ((reason ((cat clause)
                     (tense past)
                     (proc ((type material) (lex "open")))
                     (partic ((agent ((cat proper)
                                      (animate yes)
                                      (gender feminine)
                                      (lex "Ruth")))
                              (affected ((cat common) (lex "letter")))))
                     (cleft ((on {^2 partic agent})))))))))

(def-test cleft-wh-negative-formal
  "What Ruth opened was not the letter."
  ((cat clause)
   (tense past)
   (formality formal)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic affected}) (type wh) (polarity negative)))))

(def-test cleft-wh-front-adverbial
  "On Monday, what Ruth opened was the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic affected}) (type wh)))
   (circum ((time ((position front)
                   (cat pp)
                   (prep ((lex "on")))
                   (np ((cat basic-proper) (lex "Monday")))))))))

(def-test cleft-wh-modal
  "What Ruth opened must have been the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic affected}) (type wh) (tense past) (epistemic-modality "must")))))

(def-test cleft-wh-only
  "What Ruth opened was only the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic affected}) (type wh)))
   (focusing-1 ((lex "only") (on {^2 partic affected})))))

(def-test cleft-wh-only-agent
  "What only Ruth opened was the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic affected}) (type wh)))
   (focusing-1 ((lex "only") (on {^2 partic agent})))))

(def-test cleft-wh-infinitive-object
  "What Ruth wants to open is the letter."
  ((cat clause)
   (tense present)
   (cleft ((on {^2 partic phenomenon partic affected}) (type wh)))
   (proc ((type mental) (lex "want")))
   (partic ((processor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (phenomenon ((cat clause)
                         (mood to-infinitive)
                         (controlled {^ partic agent})
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((index {^4 processor index})))
                                  (affected ((cat common) (lex "letter")))))))))))

(def-test cleft-wh-demonstrative
  "What I opened was this."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (person first) (number singular)))
            (affected ((cat demonstrative-pronoun) (distance near)))))
   (cleft ((on {^2 partic affected}) (type wh)))))

(def-test cleft-refused-wh-ellipsis
  "<fail>"
  ((cat clause)
   (tense past)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic affected}) (type wh)))))

(def-test cleft-refused-left-out
  "<fail>"
  ((cat clause)
   (tense past)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic affected})))))

(def-test cleft-ellipsis-time
  "It was on Monday that Ruth did."
  ((cat clause)
   (tense past)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 circum time})))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))))

(def-test cleft-ellipsis-only
  "It was only Ruth who did."
  ((cat clause)
   (tense past)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))
   (focusing-1 ((lex "only") (on {^2 partic agent})))))

(def-test cleft-ellipsis-tag
  "It wasn't Ruth who did, was it?"
  ((cat clause)
   (tense past)
   (tag yes)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent}) (polarity negative)))))

(def-test cleft-everyone
  "It was the letter that everyone opened."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (lex "everyone")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic affected})))))

(def-test cleft-embedded-negative
  "Peter knows that it wasn't Ruth who opened the letter."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (lex "letter")))))
                         (cleft ((on {^2 partic agent}) (polarity negative)))))))))

(def-test cleft-embedded-location
  "Peter knows that it was in the garden that Ruth slept."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (proc ((type material) (effective no) (lex "sleep")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))))
                         (cleft ((on {^2 circum location})))
                         (circum ((location ((cat pp)
                                             (prep ((lex "in")))
                                             (np ((cat common) (lex "garden")))))))))))))

(def-test cleft-tense
  "It was the letter that Ruth has opened."
  ((cat clause)
   (tense present-perfect)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic affected}) (tense past)))))

(def-test cleft-its-might
  "It might be Ruth who opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent}) (tense present) (epistemic-modality "might")))))

(def-test cleft-its-cannot
  "It can't be Ruth who opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})
           (tense present)
           (epistemic-modality "can")
           (polarity negative)))))

(def-test cleft-its-question-must
  "Must it be Ruth who opens the letter?"
  ((cat clause)
   (tense present)
   (mood yes-no)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent}) (epistemic-modality "must")))))

(def-test cleft-refused-subjunctive
  "<fail>"
  ((cat clause)
   (mood bound-nominal-subjunctive)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))))

(def-test cleft-refused-to-infinitive
  "<fail>"
  ((cat clause)
   (mood to-infinitive)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (cleft ((on {^2 partic agent})))))

(def-test cleft-question-recipient
  "Is it to Sam that Ruth will give the letter?"
  ((cat clause)
   (tense future)
   (mood yes-no)
   (cleft ((on {^2 partic affected})))
   (proc ((type composite) (relation-type possessive) (lex "give")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat proper) (animate yes) (lex "Sam")))
            (possessor {^ affected})
            (possessed ((cat common) (lex "letter")))))))

(def-test cleft-recipient-me
  "It was to me that Ruth gave the letter."
  ((cat clause)
   (tense past)
   (cleft ((on {^2 partic affected})))
   (proc ((type composite) (relation-type possessive) (lex "give")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat personal-pronoun) (person first) (number singular)))
            (possessor {^ affected})
            (possessed ((cat common) (lex "letter")))))))

(def-test cleft-passive-recipient-to
  "It was to Sam that the letter was given by Ruth."
  ((cat clause)
   (tense past)
   (cleft ((on {^2 partic affected})))
   (focus {^ partic possessed})
   (proc ((type composite) (relation-type possessive) (lex "give")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat proper) (animate yes) (lex "Sam")))
            (possessor {^ affected})
            (possessed ((cat common) (lex "letter")))))))

(def-test cleft-addressee-of-clause
  "It was Sam that Ruth told that Peter slept."
  ((cat clause)
   (tense past)
   (cleft ((on {^2 partic addressee})))
   (proc ((type verbal) (lex "tell")))
   (partic ((sayer ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (addressee ((cat proper) (animate yes) (lex "Sam")))
            (verbalization ((cat clause)
                            (tense past)
                            (proc ((type material) (effective no) (lex "sleep")))
                            (partic ((agent ((cat proper)
                                             (animate yes)
                                             (gender masculine)
                                             (lex "Peter")))))))))))

(def-test cleft-addressee-of-story
  "It was to Sam that Ruth told the story."
  ((cat clause)
   (tense past)
   (cleft ((on {^2 partic addressee})))
   (proc ((type verbal) (lex "tell")))
   (partic ((sayer ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (addressee ((cat proper) (animate yes) (lex "Sam")))
            (verbalization ((cat common) (lex "story")))))))

(def-test cleft-header
  "Saturday -- It was this letter that the nurse opened."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common) (animate yes) (gender feminine) (lex "nurse")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (circum ((time ((cat date) (day-name ((lex "Saturday"))) (position header)))))
   (cleft ((on {^2 partic affected})))))

(def-test cleft-header-wh
  "Saturday -- What the nurse opened was this letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common) (animate yes) (gender feminine) (lex "nurse")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (circum ((time ((cat date) (day-name ((lex "Saturday"))) (position header)))))
   (cleft ((on {^2 partic affected}) (type wh)))))

(def-test cleft-header-conjunction
  "Saturday -- It was this letter that the nurse opened and Peter opened the letter."
  ((cat clause)
   (complex conjunction)
   (circum ((time ((cat date) (day-name ((lex "Saturday"))) (position header)))))
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat common)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "nurse")))
                         (affected ((cat common) (distance near) (lex "letter")))))
                (cleft ((on {^2 partic affected}))))
               ((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter")))
                         (affected ((cat common) (lex "letter"))))))))))

(def-test cleft-ellipsis-below
  "It's this letter that Peter knows that Ruth did."
  ((cat clause)
   (tense present)
   (cleft ((on {^2 partic phenomenon partic affected})))
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (verb-phrase-ellipsis yes)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (distance near) (lex "letter")))))))))))

(def-test cleft-ellipsis-below-recipient
  "It's Sam that Peter knows that Ruth did."
  ((cat clause)
   (tense present)
   (cleft ((on {^2 partic phenomenon partic affected})))
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (verb-phrase-ellipsis yes)
                         (proc ((type composite) (relation-type possessive) (lex "give")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat proper) (animate yes) (lex "Sam")))
                                  (possessor {^ affected})
                                  (possessed ((cat common) (lex "letter")))))))))))

(def-test cleft-refused-existential-below
  "<fail>"
  ((cat clause)
   (tense present)
   (cleft ((on {^2 partic phenomenon partic located})))
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (proc ((type existential)))
                         (partic ((located ((cat common) (definite no) (lex "letter")))))))))))

(def-test cleft-refused-agentless-below
  "<fail>"
  ((cat clause)
   (tense present)
   (cleft ((on {^2 partic phenomenon partic agent})))
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (focus {^ partic affected})
                         (agentless yes)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (distance near) (lex "letter")))))))))))

(def-test cleft-refused-subject-of-for-to
  "<fail>"
  ((cat clause)
   (tense present)
   (cleft ((on {^2 partic phenomenon partic agent})))
   (proc ((type mental) (lex "want")))
   (partic ((processor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (phenomenon ((cat clause)
                         (mood for-to-infinitive)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender masculine)
                                          (lex "Peter")))
                                  (affected ((cat common) (lex "letter")))))))))))

(def-test cleft-refused-subject-of-infinitive
  "<fail>"
  ((cat clause)
   (tense present)
   (cleft ((on {^2 partic phenomenon partic agent})))
   (proc ((type mental) (lex "want")))
   (partic ((processor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (phenomenon ((cat clause)
                         (mood to-infinitive)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender masculine)
                                          (lex "Peter")))
                                  (affected ((cat common) (lex "letter")))))))))))

(def-test cleft-refused-in-subject-below
  "<fail>"
  ((cat clause)
   (tense present)
   (cleft ((on {^2 partic phenomenon partic agent partic affected})))
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat clause)
                                          (mood present-participle)
                                          (proc ((type material) (lex "open")))
                                          (partic ((affected ((cat common)
                                                              (distance near)
                                                              (lex "letter")))))))
                                  (affected ((cat proper)
                                             (animate yes)
                                             (gender feminine)
                                             (lex "Ruth")))))))))))

(def-test cleft-refused-in-subject
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat clause)
                    (mood present-participle)
                    (proc ((type material) (lex "open")))
                    (partic ((affected ((cat common) (lex "letter")))))))
            (affected ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (cleft ((on {^2 partic agent partic affected})))))

(def-test cleft-refused-subject-of-cleft-below
  "<fail>"
  ((cat clause)
   (tense present)
   (cleft ((on {^2 partic phenomenon partic agent})))
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (distance near) (lex "letter")))))
                         (cleft ((on {^2 partic affected})))))))))

(def-test cleft-refused-pronoun-it
  "<fail>"
  ((cat clause)
   (proc ((type composite) (relation-type possessive) (lex "give")))
   (partic ((agent ((cat proper) (lex "John")))
            (affected ((cat proper) (lex "Mary")))
            (possessor {^ affected})
            (possessed ((cat pronoun)))))
   (cleft ((on {^2 partic possessed})))))

;; ============================================================
;; TOPICALIZATION
;; ============================================================
;; (topic ((on {^2 partic affected}))) moves a participant or a role of pred-modif, also of a clause inside this one,
;; before the subject: This letter, Ruth opened.  See code/topic.lisp.  In "<fail>" the phrase cannot be moved, or the
;; clause is not a statement or a clause with that.

(def-test topic-affected
  "This letter, Ruth opened."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))))

(def-test topic-time
  "This letter, Ruth opened on Monday."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))))

(def-test topic-negative
  "This letter, Ruth didn't open."
  ((cat clause)
   (tense past)
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))))

(def-test topic-negative-formal
  "This letter, Ruth did not open."
  ((cat clause)
   (tense past)
   (polarity negative)
   (formality formal)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))))

(def-test topic-tag
  "This letter, Ruth opened, didn't she?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))))

(def-test topic-tag-negative
  "This letter, Ruth didn't open, did she?"
  ((cat clause)
   (tense past)
   (tag yes)
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))))

(def-test topic-tag-words
  "This letter, Ruth opened, right?"
  ((cat clause)
   (tense past)
   (tag ((lex "right")))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))))

(def-test topic-even
  "Even this letter, Ruth opened."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (focusing-1 ((lex "even") (on {^2 partic affected})))))

(def-test topic-also
  "This letter, Ruth also opened."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (focusing-1 ((lex "also") (on {^2 partic affected})))))

(def-test topic-too
  "This letter, Ruth opened too."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (focusing-1 ((lex "too") (on {^2 partic affected})))))

(def-test topic-either
  "This letter, Ruth didn't open either."
  ((cat clause)
   (tense past)
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (focusing-1 ((lex "too") (on {^2 partic affected})))))

(def-test topic-only-agent
  "This letter, only Ruth opened."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (focusing-1 ((lex "only") (on {^2 partic agent})))))

(def-test topic-only-time
  "This letter, Ruth only opened on Monday."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))
   (focusing-1 ((lex "only") (on {^2 circum time})))))

(def-test topic-alone
  "This letter alone, Ruth opened."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (focusing-1 ((lex "alone") (on {^2 partic affected})))))

(def-test topic-even-negative
  "Even this letter, Ruth didn't open."
  ((cat clause)
   (tense past)
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (focusing-1 ((lex "even") (on {^2 partic affected})))))

(def-test topic-especially-negative
  "Especially this letter, Ruth didn't open."
  ((cat clause)
   (tense past)
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (focusing-1 ((lex "especially") (on {^2 partic affected})))))

(def-test topic-only
  "Only this letter did Ruth open."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (focusing-1 ((lex "only") (on {^2 partic affected})))))

(def-test topic-only-adjacent
  "Only this letter did Ruth open."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (focusing-1 ((lex "only") (on {^2 partic affected}) (place adjacent)))))

(def-test topic-refused-just
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (focusing-1 ((lex "just") (on {^2 partic affected})))))

(def-test topic-adverb-only
  "Only this letter did Ruth open."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common)
                       (distance near)
                       (adverb ((lex "only")))
                       (lex "letter")))))
   (topic ((on {^2 partic affected})))))

(def-test topic-possessed-to
  "The letter, Ruth gave to Sam."
  ((cat clause)
   (tense past)
   (topic ((on {^2 partic possessed})))
   (dative-move no)
   (proc ((type composite) (relation-type possessive) (lex "give")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat proper) (animate yes) (lex "Sam")))
            (possessor {^ affected})
            (possessed ((cat common) (lex "letter")))))))

(def-test topic-possessed
  "The letter, Ruth gave Sam."
  ((cat clause)
   (tense past)
   (topic ((on {^2 partic possessed})))
   (proc ((type composite) (relation-type possessive) (lex "give")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat proper) (animate yes) (lex "Sam")))
            (possessor {^ affected})
            (possessed ((cat common) (lex "letter")))))))

(def-test topic-recipient-default
  "To Sam, Ruth gave the letter."
  ((cat clause)
   (tense past)
   (topic ((on {^2 partic affected})))
   (proc ((type composite) (relation-type possessive) (lex "give")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat proper) (animate yes) (lex "Sam")))
            (possessor {^ affected})
            (possessed ((cat common) (lex "letter")))))))

(def-test topic-recipient-bare
  "Sam, Ruth gave the letter."
  ((cat clause)
   (tense past)
   (topic ((on {^2 partic affected})))
   (dative-move yes)
   (proc ((type composite) (relation-type possessive) (lex "give")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat proper) (animate yes) (lex "Sam")))
            (possessor {^ affected})
            (possessed ((cat common) (lex "letter")))))))

(def-test topic-recipient-to
  "To Sam, Ruth gave the letter."
  ((cat clause)
   (tense past)
   (topic ((on {^2 partic affected})))
   (dative-move no)
   (proc ((type composite) (relation-type possessive) (lex "give")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat proper) (animate yes) (lex "Sam")))
            (possessor {^ affected})
            (possessed ((cat common) (lex "letter")))))))

(def-test topic-passive-possessed
  "The letter, Sam was given by Ruth."
  ((cat clause)
   (tense past)
   (topic ((on {^2 partic possessed})))
   (focus {^ partic affected})
   (dative-move yes)
   (proc ((type composite) (relation-type possessive) (lex "give")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat proper) (animate yes) (lex "Sam")))
            (possessor {^ affected})
            (possessed ((cat common) (lex "letter")))))))

(def-test topic-attribute-noun
  "A nurse, Ruth isn't."
  ((cat clause)
   (tense present)
   (polarity negative)
   (topic ((on {^2 partic attribute})))
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat common) (definite no) (animate yes) (lex "nurse")))))))

(def-test topic-attribute
  "Tired, Ruth isn't."
  ((cat clause)
   (tense present)
   (polarity negative)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat ap) (lex "tired")))))
   (topic ((on {^2 partic attribute})))))

(def-test topic-attribute-positive
  "Tired, Ruth is."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat ap) (lex "tired")))))
   (topic ((on {^2 partic attribute})))))

(def-test topic-attribute-she
  "Tired, she is."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat personal-pronoun) (gender feminine)))
            (attribute ((cat ap) (lex "tired")))))
   (topic ((on {^2 partic attribute})))))

(def-test topic-attribute-not-me
  "Tired, I'm not."
  ((cat clause)
   (tense present)
   (polarity negative)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat personal-pronoun) (person first) (number singular)))
            (attribute ((cat ap) (lex "tired")))))
   (topic ((on {^2 partic attribute})))))

(def-test topic-instrument
  "With this key, Ruth opened this letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 pred-modif instrument})))
   (pred-modif ((instrument ((cat pp)
                             (prep ((lex "with")))
                             (np ((cat common) (distance near) (lex "key")))))))))

(def-test topic-instrument-np
  "With this key, Ruth opened this letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 pred-modif instrument np})))
   (pred-modif ((instrument ((cat pp)
                             (prep ((lex "with")))
                             (np ((cat common) (distance near) (lex "key")))))))))

(def-test topic-instrument-stays
  "This letter, Ruth opened with this key on Monday."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (pred-modif ((instrument ((cat pp)
                             (prep ((lex "with")))
                             (np ((cat common) (distance near) (lex "key")))))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))))

(def-test topic-that-clause
  "That Ruth opened this letter, Peter knows."
  ((cat clause)
   (tense present)
   (topic ((on {^2 partic phenomenon})))
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (distance near) (lex "letter")))))))))))

(def-test topic-whether-clause
  "Whether Ruth opened this letter, Peter knows."
  ((cat clause)
   (tense present)
   (topic ((on {^2 partic phenomenon})))
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood bound-nominal-declarative)
                         (binder ((lex "whether")))
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (distance near) (lex "letter")))))))))))

(def-test topic-infinitive-object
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

(def-test topic-long-distance
  "This letter, Peter knows that Ruth opened."
  ((cat clause)
   (tense present)
   (topic ((on {^2 partic phenomenon partic affected})))
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (distance near) (lex "letter")))))))))))

(def-test topic-long-distance-no-that
  "This letter, Peter knows Ruth opened."
  ((cat clause)
   (tense present)
   (topic ((on {^2 partic phenomenon partic affected})))
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood bound-nominal-declarative)
                         (binder ((lex "")))
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (distance near) (lex "letter")))))))))))

(def-test topic-long-distance-whether
  "This letter, Peter knows whether Ruth opened."
  ((cat clause)
   (tense present)
   (topic ((on {^2 partic phenomenon partic affected})))
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood bound-nominal-declarative)
                         (binder ((lex "whether")))
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (distance near) (lex "letter")))))))))))

(def-test topic-me
  "Me, Peter saw."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "see")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat personal-pronoun) (person first) (number singular)))))
   (topic ((on {^2 partic affected})))))

(def-test topic-by
  "By Ruth, this letter was opened."
  ((cat clause)
   (tense past)
   (focus {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic agent})))))

(def-test topic-refused-subject-passive
  "<fail>"
  ((cat clause)
   (tense past)
   (focus {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))))

(def-test topic-location-time
  "This letter, Ruth opened in the garden on Monday."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))))))

(def-test topic-front-adverbial
  "On Monday, this letter, Ruth opened."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))
   (front-adverbial-1 {^ circum time})))

(def-test topic-front-and-end
  "On Monday, this letter, Ruth opened in the garden."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))))
   (front-adverbial-1 {^ circum time})))

(def-test topic-relater
  "However, this letter, Ruth opened."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (relaters ((time ((cat adv) (lex "however")))))))

(def-test topic-response
  "Yes, this letter, Ruth opened."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (response ((lex "yes")))))

(def-test topic-addressee
  "Peter, this letter, Ruth opened."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (addressee ((cat proper) (lex "Peter")))))

(def-test topic-addressee-end
  "This letter, Ruth opened, Peter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (addressee ((cat proper) (lex "Peter") (position end)))))

(def-test topic-embedded
  "Peter knows that this letter, Ruth opened."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (distance near) (lex "letter")))))
                         (topic ((on {^2 partic affected})))))))))

(def-test topic-refused-whether
  "<fail>"
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood bound-nominal-declarative)
                         (binder ((lex "whether")))
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (distance near) (lex "letter")))))
                         (topic ((on {^2 partic affected})))))))))

(def-test topic-refused-no-that
  "<fail>"
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood bound-nominal-declarative)
                         (binder ((lex "")))
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (distance near) (lex "letter")))))
                         (topic ((on {^2 partic affected})))))))))

(def-test topic-conjoined
  "This letter, Ruth opened and the letter, Peter opened."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")))
                         (affected ((cat common) (distance near) (lex "letter")))))
                (topic ((on {^2 partic affected}))))
               ((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter")))
                         (affected ((cat common) (lex "letter")))))
                (topic ((on {^2 partic affected}))))))))

(def-test topic-conjoined-second
  "Ruth opened the letter but this letter, Peter didn't open."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "but")))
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
                (polarity negative)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter")))
                         (affected ((cat common) (distance near) (lex "letter")))))
                (topic ((on {^2 partic affected}))))))))

(def-test topic-conjoined-first
  "This letter, Ruth opened and Peter opened the letter."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")))
                         (affected ((cat common) (distance near) (lex "letter")))))
                (topic ((on {^2 partic affected}))))
               ((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter")))
                         (affected ((cat common) (lex "letter"))))))))))

(def-test topic-ellipsis-negative
  "This letter, Ruth didn't."
  ((cat clause)
   (tense past)
   (polarity negative)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))))

(def-test topic-ellipsis
  "This letter, Ruth did."
  ((cat clause)
   (tense past)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))))

(def-test topic-ellipsis-even
  "Even this letter, Ruth didn't."
  ((cat clause)
   (tense past)
   (polarity negative)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (focusing-1 ((lex "even") (on {^2 partic affected})))))

(def-test topic-ellipsis-instrument
  "With this key, Ruth did."
  ((cat clause)
   (tense past)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 pred-modif instrument})))
   (pred-modif ((instrument ((cat pp)
                             (prep ((lex "with")))
                             (np ((cat common) (distance near) (lex "key")))))))))

(def-test topic-ellipsis-recipient
  "To Sam, Ruth did."
  ((cat clause)
   (tense past)
   (topic ((on {^2 partic affected})))
   (verb-phrase-ellipsis yes)
   (proc ((type composite) (relation-type possessive) (lex "give")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat proper) (animate yes) (lex "Sam")))
            (possessor {^ affected})
            (possessed ((cat common) (lex "letter")))))))

(def-test topic-refused-subject
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic agent})))))

(def-test topic-refused-it
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat personal-pronoun) (gender neuter)))))
   (topic ((on {^2 partic affected})))))

(def-test topic-refused-part
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected distance})))))

(def-test topic-refused-circum
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 circum time})))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))))

(def-test topic-refused-missing
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic nosuch})))))

(def-test topic-refused-no-on
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on none)))))

(def-test topic-refused-path
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic {^ partic affected})))

(def-test topic-refused-path-missing
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic {^ partic nosuch})))

(def-test topic-refused-yes
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic yes)))

(def-test topic-refused-unknown-feature
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected}) (type wh)))))

(def-test topic-none
  "Ruth opened this letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic none)))

(def-test topic-no
  "Ruth opened this letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic no)))

(def-test topic-refused-cleft
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (cleft ((on {^2 partic agent})))))

(def-test topic-refused-question
  "<fail>"
  ((cat clause)
   (tense past)
   (mood yes-no)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))))

(def-test topic-nothing
  "Nothing did Ruth open."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat quantified-pronoun) (lex "nothing")))))
   (topic ((on {^2 partic affected})))))

(def-test topic-no-letter
  "No letter did Ruth open."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (total -) (lex "letter")))))
   (topic ((on {^2 partic affected})))))

(def-test topic-refused-existential
  "<fail>"
  ((cat clause)
   (tense past)
   (topic ((on {^2 partic located})))
   (proc ((type existential)))
   (partic ((located ((cat common) (definite no) (lex "letter")))))))

(def-test topic-refused-imperative
  "<fail>"
  ((cat clause)
   (mood imperative)
   (topic ((on {^2 partic affected})))
   (proc ((type material) (lex "open")))
   (partic ((affected ((cat common) (distance near) (lex "letter")))))))

(def-test topic-refused-wh
  "<fail>"
  ((cat clause)
   (mood wh)
   (scope {^ partic agent})
   (tense past)
   (topic ((on {^2 partic affected})))
   (proc ((type material) (lex "open")))
   (partic ((agent ((animate yes)))
            (affected ((cat common) (distance near) (lex "letter")))))))

(def-test topic-refused-infinitive
  "<fail>"
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "want")))
   (partic ((processor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (phenomenon ((cat clause)
                         (topic ((on {^2 partic affected})))
                         (mood to-infinitive)
                         (controlled {^ partic agent})
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((index {^4 processor index})))
                                  (affected ((cat common) (lex "letter")))))))))))

(def-test topic-refused-conjunction
  "<fail>"
  ((cat clause)
   (complex conjunction)
   (topic ((on {^2 distinct ~1 partic affected})))
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")))
                         (affected ((cat common) (distance near) (lex "letter"))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter")))
                         (affected ((cat common) (lex "letter"))))))))))

(def-test topic-refused-embedded-subject
  "<fail>"
  ((cat clause)
   (tense present)
   (topic ((on {^2 partic phenomenon partic agent})))
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (distance near) (lex "letter")))))))))))

(def-test topic-refused-two
  "<fail>"
  ((cat clause)
   (tense present)
   (topic ((on {^2 partic phenomenon partic affected})))
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (topic ((on {^2 partic possessed})))
                         (proc ((type composite) (relation-type possessive) (lex "give")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat proper) (animate yes) (lex "Sam")))
                                  (possessor {^ affected})
                                  (possessed ((cat common) (lex "letter")))))))))))

(def-test topic-refused-twice
  "<fail>"
  ((cat clause)
   (tense present)
   (topic ((on {^2 partic phenomenon partic affected})))
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (distance near) (lex "letter")))))
                         (topic ((on {^2 partic affected})))))))))

(def-test topic-refused-topic-and-cleft
  "<fail>"
  ((cat clause)
   (tense present)
   (topic ((on {^2 partic phenomenon partic affected})))
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (distance near) (lex "letter")))))
                         (cleft ((on {^2 partic affected})))))))))

(def-test topic-cleft-below
  "This letter, Peter knows that it was Ruth who opened."
  ((cat clause)
   (tense present)
   (topic ((on {^2 partic phenomenon partic affected})))
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (distance near) (lex "letter")))))
                         (cleft ((on {^2 partic agent})))))))))

(def-test topic-refused-only-below
  "<fail>"
  ((cat clause)
   (tense present)
   (topic ((on {^2 partic phenomenon partic affected})))
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (distance near) (lex "letter")))))
                         (focusing-1 ((lex "only") (on {^2 partic affected})))))))))

(def-test topic-topic-in-topic
  "That this letter, Ruth opened, Peter knows."
  ((cat clause)
   (tense present)
   (topic ((on {^2 partic phenomenon})))
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (distance near) (lex "letter")))))
                         (topic ((on {^2 partic affected})))))))))

(def-test topic-quoted
  "``This letter, Ruth opened,'' Peter said."
  ((cat clause)
   (tense past)
   (proc ((type verbal) (lex "say")))
   (partic ((sayer ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (verbalization ((cat clause)
                            (mood declarative)
                            (quoted yes)
                            (position front)
                            (tense past)
                            (proc ((type material) (lex "open")))
                            (partic ((agent ((cat proper)
                                             (animate yes)
                                             (gender feminine)
                                             (lex "Ruth")))
                                     (affected ((cat common)
                                                (distance near)
                                                (lex "letter")))))
                            (topic ((on {^2 partic affected})))))))))

(def-test topic-quoted-end
  "Peter said, ``This letter, Ruth opened.''"
  ((cat clause)
   (tense past)
   (proc ((type verbal) (lex "say")))
   (partic ((sayer ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (verbalization ((cat clause)
                            (mood declarative)
                            (quoted yes)
                            (tense past)
                            (proc ((type material) (lex "open")))
                            (partic ((agent ((cat proper)
                                             (animate yes)
                                             (gender feminine)
                                             (lex "Ruth")))
                                     (affected ((cat common)
                                                (distance near)
                                                (lex "letter")))))
                            (topic ((on {^2 partic affected})))))))))

(def-test topic-in-relative
  "The nurse who knows that this letter, Ruth opened slept."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat common)
                    (animate yes)
                    (lex "nurse")
                    (qualifier ((cat clause)
                                (mood relative)
                                (restrictive yes)
                                (tense present)
                                (scope {^ partic processor})
                                (proc ((type mental) (lex "know")))
                                (partic ((processor ((cat common)))
                                         (phenomenon ((cat clause)
                                                      (tense past)
                                                      (proc ((type material) (lex "open")))
                                                      (partic ((agent ((cat proper)
                                                                       (animate yes)
                                                                       (gender feminine)
                                                                       (lex "Ruth")))
                                                               (affected ((cat common)
                                                                          (distance near)
                                                                          (lex "letter")))))
                                                      (topic ((on {^2 partic affected})))))))))))))))

(def-test topic-subject-conjunction
  "This letter, Ruth and Peter opened."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper)
                    (complex conjunction)
                    (distinct ~(((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))
                                ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter"))))))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))))

(def-test topic-conjunction
  "Ruth and Peter, she saw."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "see")))
   (partic ((agent ((cat personal-pronoun) (gender feminine)))
            (affected ((cat proper)
                       (complex conjunction)
                       (distinct ~(((cat proper)
                                    (animate yes)
                                    (gender feminine)
                                    (lex "Ruth"))
                                   ((cat proper)
                                    (animate yes)
                                    (gender masculine)
                                    (lex "Peter"))))))))
   (topic ((on {^2 partic affected})))))

(def-test topic-present-perfect
  "This letter, Ruth has opened."
  ((cat clause)
   (tense present-perfect)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))))

(def-test topic-future
  "This letter, she'll open."
  ((cat clause)
   (tense future)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (gender feminine)))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))))

(def-test topic-with-relative
  "The letter that Peter sent, Ruth opened."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common)
                       (lex "letter")
                       (qualifier ((cat clause)
                                   (mood relative)
                                   (restrictive yes)
                                   (tense past)
                                   (scope {^ partic affected})
                                   (proc ((type material) (lex "send")))
                                   (partic ((agent ((cat proper)
                                                    (animate yes)
                                                    (gender masculine)
                                                    (lex "Peter")))
                                            (affected ((cat common)))))))))))
   (topic ((on {^2 partic affected})))))

(def-test topic-particle
  "This letter, Ruth picked up."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "pick") (particle "up")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))))

(def-test topic-apposition
  "The nurse, my sister, Ruth saw."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "see")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat np)
                       (complex apposition)
                       (restrictive no)
                       (distinct ~(((cat common)
                                    (animate yes)
                                    (gender feminine)
                                    (lex "nurse"))
                                   ((cat common)
                                    (possessor ((cat personal-pronoun)
                                                (person first)
                                                (number singular)))
                                    (lex "sister"))))))))
   (topic ((on {^2 partic affected})))))

(def-test topic-long-distance-recipient-to
  "Sam, Peter knows that Ruth gave the letter to."
  ((cat clause)
   (tense present)
   (topic ((on {^2 partic phenomenon partic affected})))
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (dative-move no)
                         (proc ((type composite) (relation-type possessive) (lex "give")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat proper) (animate yes) (lex "Sam")))
                                  (possessor {^ affected})
                                  (possessed ((cat common) (lex "letter")))))))))))

(def-test topic-long-distance-recipient
  "Sam, Peter knows that Ruth gave the letter."
  ((cat clause)
   (tense present)
   (topic ((on {^2 partic phenomenon partic affected})))
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (proc ((type composite) (relation-type possessive) (lex "give")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat proper) (animate yes) (lex "Sam")))
                                  (possessor {^ affected})
                                  (possessed ((cat common) (lex "letter")))))))))))

(def-test topic-reason
  "This letter, Ruth opened because the letter was open."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (circum ((reason ((cat clause)
                     (mood bound-adverbial)
                     (tense past)
                     (binder ((lex "because")))
                     (proc ((type ascriptive)))
                     (partic ((carrier ((cat common) (lex "letter")))
                              (attribute ((cat ap) (lex "open")))))))))))

(def-test topic-reason-front
  "Because the letter was open, this letter, Ruth opened."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (circum ((reason ((cat clause)
                     (position front)
                     (mood bound-adverbial)
                     (tense past)
                     (binder ((lex "because")))
                     (proc ((type ascriptive)))
                     (partic ((carrier ((cat common) (lex "letter")))
                              (attribute ((cat ap) (lex "open")))))))))))

(def-test topic-header
  "Saturday -- This letter, the nurse opened."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common) (animate yes) (gender feminine) (lex "nurse")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (circum ((time ((cat date) (day-name ((lex "Saturday"))) (position header)))))))

(def-test topic-header-front
  "Saturday -- In the garden, this letter, the nurse opened."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common) (animate yes) (gender feminine) (lex "nurse")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (circum ((location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))
            (time ((cat date) (day-name ((lex "Saturday"))) (position header)))))
   (front-adverbial-1 {^ circum location})))

(def-test topic-location
  "In the garden, Ruth opened this letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 pred-modif location})))
   (pred-modif ((location ((cat pp)
                           (prep ((lex "in")))
                           (np ((cat common) (lex "garden")))))))))

(def-test topic-spatial
  "On the table, this letter was."
  ((cat clause)
   (tense past)
   (topic ((on {^2 partic location})))
   (proc ((type spatial)))
   (partic ((located ((cat common) (distance near) (lex "letter")))
            (location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))))

(def-test topic-long-distance-two
  "This letter, Peter thinks that Peter knows that Ruth opened."
  ((cat clause)
   (tense present)
   (topic ((on {^2 partic phenomenon partic phenomenon partic affected})))
   (proc ((type mental) (lex "think")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense present)
                         (proc ((type mental) (lex "know")))
                         (partic ((processor ((cat proper)
                                              (animate yes)
                                              (gender masculine)
                                              (lex "Peter")))
                                  (phenomenon ((cat clause)
                                               (tense past)
                                               (proc ((type material) (lex "open")))
                                               (partic ((agent ((cat proper)
                                                                (animate yes)
                                                                (gender feminine)
                                                                (lex "Ruth")))
                                                        (affected ((cat common)
                                                                   (distance near)
                                                                   (lex "letter")))))))))))))))

(def-test topic-embedded-long-distance
  "Peter thinks that this letter, Peter knows that Ruth opened."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "think")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense present)
                         (topic ((on {^2 partic phenomenon partic affected})))
                         (proc ((type mental) (lex "know")))
                         (partic ((processor ((cat proper)
                                              (animate yes)
                                              (gender masculine)
                                              (lex "Peter")))
                                  (phenomenon ((cat clause)
                                               (tense past)
                                               (proc ((type material) (lex "open")))
                                               (partic ((agent ((cat proper)
                                                                (animate yes)
                                                                (gender feminine)
                                                                (lex "Ruth")))
                                                        (affected ((cat common)
                                                                   (distance near)
                                                                   (lex "letter")))))))))))))))

(def-test topic-reflexive
  "Herself, Ruth hurt."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "hurt") (reflexive yes)))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat personal-pronoun)))))
   (topic ((on {^2 partic affected})))))

(def-test topic-identifier
  "The nurse, Ruth is."
  ((cat clause)
   (tense present)
   (topic ((on {^2 partic identifier})))
   (proc ((type ascriptive) (mode equative)))
   (partic ((identified ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (identifier ((cat common) (animate yes) (gender feminine) (lex "nurse")))))))

(def-test topic-possession
  "This letter, Ruth has."
  ((cat clause)
   (tense present)
   (topic ((on {^2 partic possessed})))
   (proc ((type possessive)))
   (partic ((possessor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (possessed ((cat common) (distance near) (lex "letter")))))))

(def-test topic-lexical
  "Peter, Ruth influenced."
  ((cat clause)
   (tense past)
   (topic ((on {^2 lex-roles influence})))
   (proc ((type lexical)
          (lex "influence")
          (subcat ((1 {^3 lex-roles influencer}) (2 {^3 lex-roles influence})))))
   (lex-roles ((influencer ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (influence ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))))

(def-test topic-story
  "The story, Peter told Ruth."
  ((cat clause)
   (tense past)
   (topic ((on {^2 partic verbalization})))
   (proc ((type verbal) (lex "tell")))
   (partic ((sayer ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (addressee ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (verbalization ((cat common) (lex "story")))))))

(def-test topic-addressee-of-story
  "To Ruth, Peter told the story."
  ((cat clause)
   (tense past)
   (topic ((on {^2 partic addressee})))
   (proc ((type verbal) (lex "tell")))
   (partic ((sayer ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (addressee ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (verbalization ((cat common) (lex "story")))))))

(def-test topic-in-question
  "Does Peter think that this letter, Ruth opened?"
  ((cat clause)
   (tense present)
   (mood yes-no)
   (proc ((type mental) (lex "think")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (distance near) (lex "letter")))))
                         (topic ((on {^2 partic affected})))))))))

(def-test topic-ellipsis-below
  "This letter, Peter knows that Ruth did."
  ((cat clause)
   (tense present)
   (topic ((on {^2 partic phenomenon partic affected})))
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (verb-phrase-ellipsis yes)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (distance near) (lex "letter")))))))))))

(def-test topic-ellipsis-clause
  "That Ruth opened this letter, Peter does."
  ((cat clause)
   (tense present)
   (verb-phrase-ellipsis yes)
   (topic ((on {^2 partic phenomenon})))
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (distance near) (lex "letter")))))))))))

(def-test topic-already
  "This letter, Ruth has already opened."
  ((cat clause)
   (tense present-perfect)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (adverb ((lex "already")))))

(def-test topic-or
  "The letter or this letter, Ruth opened."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common)
                       (complex conjunction)
                       (conjunction ((lex "or")))
                       (distinct ~(((cat common) (lex "letter"))
                                   ((cat common) (distance near) (lex "letter"))))))))
   (topic ((on {^2 partic affected})))))

(def-test topic-places-at-the-end
  "This letter, Ruth opened on Monday in the garden."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (end-adverbial-1 {^ circum time})
   (end-adverbial-2 {^ circum location})
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))))))

(def-test topic-refused-asked-below
  "<fail>"
  ((cat clause)
   (mood wh)
   (tense present)
   (scope {^ partic phenomenon partic agent})
   (proc ((type mental) (lex "think")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (distance near) (lex "letter")))))
                         (topic ((on {^2 partic affected})))))))))

(def-test topic-refused-agentless
  "<fail>"
  ((cat clause)
   (tense past)
   (focus {^ partic affected})
   (agentless yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic agent})))))

(def-test topic-refused-agentless-below
  "<fail>"
  ((cat clause)
   (tense present)
   (topic ((on {^2 partic phenomenon partic agent})))
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (focus {^ partic affected})
                         (agentless yes)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (distance near) (lex "letter")))))))))))

(def-test topic-refused-existential-below
  "<fail>"
  ((cat clause)
   (tense present)
   (topic ((on {^2 partic phenomenon partic located})))
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (proc ((type existential)))
                         (partic ((located ((cat common) (definite no) (lex "letter")))))))))))

(def-test topic-refused-passive-subject-below
  "<fail>"
  ((cat clause)
   (tense present)
   (topic ((on {^2 partic phenomenon partic affected})))
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (focus {^ partic affected})
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (distance near) (lex "letter")))))))))))

(def-test topic-refused-subject-of-infinitive
  "<fail>"
  ((cat clause)
   (tense present)
   (topic ((on {^2 partic phenomenon partic agent})))
   (proc ((type mental) (lex "want")))
   (partic ((processor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (phenomenon ((cat clause)
                         (mood to-infinitive)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender masculine)
                                          (lex "Peter")))
                                  (affected ((cat common) (lex "letter")))))))))))

(def-test topic-refused-subject-of-for-to
  "<fail>"
  ((cat clause)
   (tense present)
   (topic ((on {^2 partic phenomenon partic agent})))
   (proc ((type mental) (lex "want")))
   (partic ((processor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (phenomenon ((cat clause)
                         (mood for-to-infinitive)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender masculine)
                                          (lex "Peter")))
                                  (affected ((cat common) (lex "letter")))))))))))

(def-test topic-refused-in-subject
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "surprise")))
   (partic ((agent ((cat clause)
                    (mood present-participle)
                    (proc ((type material) (lex "open")))
                    (partic ((agent none) (affected ((cat common) (lex "letter")))))))
            (affected ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (topic ((on {^2 partic agent partic affected})))))

(def-test topic-refused-in-subject-below
  "<fail>"
  ((cat clause)
   (tense present)
   (topic ((on {^2 partic phenomenon partic agent partic affected})))
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat clause)
                                          (mood present-participle)
                                          (proc ((type material) (lex "open")))
                                          (partic ((affected ((cat common)
                                                              (distance near)
                                                              (lex "letter")))))))
                                  (affected ((cat proper)
                                             (animate yes)
                                             (gender feminine)
                                             (lex "Ruth")))))))))))

(def-test topic-refused-ellipsis-above
  "<fail>"
  ((cat clause)
   (tense present)
   (verb-phrase-ellipsis yes)
   (topic ((on {^2 partic phenomenon partic affected})))
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (distance near) (lex "letter")))))))))))

(def-test topic-few
  "Few of the letters did Ruth open."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common)
                       (lex "letter")
                       (number plural)
                       (total none)
                       (orientation -)
                       (exact no)))))
   (topic ((on {^2 partic affected})))))

(def-test topic-refused-quoted
  "<fail>"
  ((cat clause)
   (tense past)
   (topic ((on {^2 partic verbalization})))
   (proc ((type verbal) (lex "say")))
   (partic ((sayer ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (verbalization ((cat clause)
                            (mood declarative)
                            (quoted yes)
                            (tense past)
                            (proc ((type material) (lex "open")))
                            (partic ((agent ((cat proper)
                                             (animate yes)
                                             (gender feminine)
                                             (lex "Ruth")))
                                     (affected ((cat common)
                                                (distance near)
                                                (lex "letter")))))))))))

(def-test topic-refused-in-quoted
  "<fail>"
  ((cat clause)
   (tense past)
   (topic ((on {^2 partic verbalization partic affected})))
   (proc ((type verbal) (lex "say")))
   (partic ((sayer ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (verbalization ((cat clause)
                            (mood declarative)
                            (quoted yes)
                            (tense past)
                            (proc ((type material) (lex "open")))
                            (partic ((agent ((cat proper)
                                             (animate yes)
                                             (gender feminine)
                                             (lex "Ruth")))
                                     (affected ((cat common)
                                                (distance near)
                                                (lex "letter")))))))))))

(def-test topic-refused-in-adverbial
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
   (circum ((reason ((cat clause)
                     (tense past)
                     (mood bound-adverbial)
                     (binder ((lex "because")))
                     (proc ((type material) (lex "open")))
                     (partic ((agent ((cat proper)
                                      (animate yes)
                                      (gender feminine)
                                      (lex "Ruth")))
                              (affected ((cat common) (distance near) (lex "letter")))))
                     (topic ((on {^2 partic affected})))))))))

(def-test topic-header-conjunction
  "Saturday -- This letter, the nurse opened and Peter opened the letter."
  ((cat clause)
   (complex conjunction)
   (circum ((time ((cat date) (day-name ((lex "Saturday"))) (position header)))))
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat common)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "nurse")))
                         (affected ((cat common) (distance near) (lex "letter")))))
                (topic ((on {^2 partic affected}))))
               ((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter")))
                         (affected ((cat common) (lex "letter"))))))))))

(def-test topic-whose-side
  "Whose side he's on, we know."
  ((cat clause)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat personal-pronoun) (person first) (number plural)))
            (phenomenon ((cat personal-pronoun)
                         (head ((gap yes)))
                         (qualifier ((cat clause)
                                     (mood possessive-relative)
                                     (scope {^ partic location np})
                                     (proc ((type locative)))
                                     (partic ((located ((cat personal-pronoun)
                                                        (gender masculine)))
                                              (location ((cat pp)
                                                         (prep ((lex "on")))
                                                         (np ((cat common)
                                                              (lex "side")
                                                              (possessor ((cat personal-pronoun)
                                                                          (gender masculine)))))))))))))))
   (topic ((on {^2 partic phenomenon})))))

(def-test topic-refused-it-no-cat
  "<fail>"
  ((cat clause)
   (proc ((type composite) (relation-type possessive) (lex "give")))
   (partic ((agent ((cat proper) (lex "John")))
            (affected ((cat proper) (lex "Mary")))
            (possessor {^ affected})
            (possessed ((cat pronoun)))))
   (topic ((on {^2 partic possessed})))))

;; ============================================================
;; INVERSION
;; ============================================================
;; (inversion yes) with a place in front puts the verb before the subject: On the table was a letter.  After a negative
;; phrase or one with only in front, the auxiliary is before the subject: Only on Monday did Ruth sleep.  With the
;; focusing adverb so and (verb-phrase-ellipsis yes): So did Peter, Neither did Peter.  See code/inversion.lisp.  In
;; "<fail>" the clause cannot be inverted.

(def-test inversion-on-the-table-was-a-letter
  "On the table was a letter."
  ((cat clause)
   (tense past)
   (inversion yes)
   (topic ((on {^2 partic location})))
   (proc ((type spatial)))
   (partic ((located ((cat common) (definite no) (lex "letter")))
            (location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))))

(def-test inversion-on-the-table-were-letters
  "On the table were letters."
  ((cat clause)
   (tense past)
   (inversion yes)
   (topic ((on {^2 partic location})))
   (proc ((type spatial)))
   (partic ((located ((cat common) (definite no) (number plural) (lex "letter")))
            (location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))))

(def-test inversion-on-the-table-is-a-letter
  "On the table is a letter."
  ((cat clause)
   (tense present)
   (inversion yes)
   (topic ((on {^2 partic location})))
   (proc ((type spatial)))
   (partic ((located ((cat common) (definite no) (lex "letter")))
            (location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))))

(def-test inversion-on-the-table-was-the-letter
  "On the table was the letter."
  ((cat clause)
   (tense past)
   (inversion yes)
   (topic ((on {^2 partic location})))
   (proc ((type spatial)))
   (partic ((located ((cat common) (lex "letter")))
            (location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))))

(def-test inversion-on-the-table-was-ruth
  "On the table was Ruth."
  ((cat clause)
   (tense past)
   (inversion yes)
   (topic ((on {^2 partic location})))
   (proc ((type spatial)))
   (partic ((located ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))))

(def-test inversion-on-the-table-has-been-a-letter
  "On the table has been a letter."
  ((cat clause)
   (tense present-perfect)
   (inversion yes)
   (topic ((on {^2 partic location})))
   (proc ((type spatial)))
   (partic ((located ((cat common) (definite no) (lex "letter")))
            (location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))))

(def-test inversion-on-the-table-must-be-a-letter
  "On the table must be a letter."
  ((cat clause)
   (tense present)
   (epistemic-modality "must")
   (inversion yes)
   (topic ((on {^2 partic location})))
   (proc ((type spatial)))
   (partic ((located ((cat common) (definite no) (lex "letter")))
            (location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))))

(def-test inversion-on-the-table-was-no-letter
  "On the table was no letter."
  ((cat clause)
   (tense past)
   (inversion yes)
   (topic ((on {^2 partic location})))
   (proc ((type spatial)))
   (partic ((located ((cat common) (total -) (lex "letter")))
            (location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))))

(def-test inversion-on-the-table-were-the-letter-and-the-key
  "On the table were the letter and the key."
  ((cat clause)
   (tense past)
   (inversion yes)
   (topic ((on {^2 partic location})))
   (proc ((type spatial)))
   (partic ((located ((cat common)
                      (complex conjunction)
                      (distinct ~(((cat common) (lex "letter"))
                                  ((cat common) (lex "key"))))))
            (location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))))

(def-test inversion-on-the-table-was-a-letter-on-monday
  "On the table was a letter on Monday."
  ((cat clause)
   (tense past)
   (inversion yes)
   (topic ((on {^2 partic location})))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))
   (proc ((type spatial)))
   (partic ((located ((cat common) (definite no) (lex "letter")))
            (location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))))

(def-test inversion-on-monday-on-the-table-was-a-letter
  "On Monday, on the table was a letter."
  ((cat clause)
   (tense past)
   (inversion yes)
   (topic ((on {^2 partic location})))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))
   (front-adverbial-1 {^ circum time})
   (proc ((type spatial)))
   (partic ((located ((cat common) (definite no) (lex "letter")))
            (location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))))

(def-test inversion-however-on-the-table-was-a-letter
  "However, on the table was a letter."
  ((cat clause)
   (tense past)
   (inversion yes)
   (topic ((on {^2 partic location})))
   (relaters ((time ((cat adv) (lex "however")))))
   (proc ((type spatial)))
   (partic ((located ((cat common) (definite no) (lex "letter")))
            (location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))))

(def-test inversion-yes-on-the-table-was-a-letter
  "Yes, on the table was a letter."
  ((cat clause)
   (tense past)
   (inversion yes)
   (topic ((on {^2 partic location})))
   (response ((lex "yes")))
   (proc ((type spatial)))
   (partic ((located ((cat common) (definite no) (lex "letter")))
            (location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))))

(def-test inversion-in-the-garden-stood-a-nurse
  "In the garden stood a nurse."
  ((cat clause)
   (tense past)
   (inversion yes)
   (circum ((location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))))
   (front-adverbial-1 {^ circum location})
   (proc ((type material) (effective no) (lex "stand")))
   (partic ((agent ((cat common) (definite no) (animate yes) (lex "nurse")))))))

(def-test inversion-in-the-garden-stood-a-nurse-position
  "In the garden stood a nurse."
  ((cat clause)
   (tense past)
   (inversion yes)
   (circum ((location ((cat pp)
                       (prep ((lex "in")))
                       (np ((cat common) (lex "garden")))
                       (position front)))))
   (proc ((type material) (effective no) (lex "stand")))
   (partic ((agent ((cat common) (definite no) (animate yes) (lex "nurse")))))))

(def-test inversion-in-the-garden-stood-a-nurse-on-monday
  "In the garden stood a nurse on Monday."
  ((cat clause)
   (tense past)
   (inversion yes)
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))))
   (front-adverbial-1 {^ circum location})
   (proc ((type material) (effective no) (lex "stand")))
   (partic ((agent ((cat common) (definite no) (animate yes) (lex "nurse")))))))

(def-test inversion-on-monday-in-the-garden-stood-a-nurse
  "On Monday, in the garden stood a nurse."
  ((cat clause)
   (tense past)
   (inversion yes)
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))))
   (front-adverbial-1 {^ circum time})
   (front-adverbial-2 {^ circum location})
   (proc ((type material) (effective no) (lex "stand")))
   (partic ((agent ((cat common) (definite no) (animate yes) (lex "nurse")))))))

(def-test inversion-here-comes-the-nurse
  "Here comes the nurse."
  ((cat clause)
   (tense present)
   (inversion yes)
   (circum ((location ((cat adv) (lex "here")))))
   (front-adverbial-1 {^ circum location})
   (proc ((type material) (effective no) (lex "come")))
   (partic ((agent ((cat common) (animate yes) (gender feminine) (lex "nurse")))))))

(def-test inversion-here-comes-the-nurse-own
  "Here comes the nurse."
  ((cat clause)
   (tense present)
   (inversion yes)
   (front-adverbial-1 ((cat adv) (lex "here")))
   (proc ((type material) (effective no) (lex "come")))
   (partic ((agent ((cat common) (animate yes) (gender feminine) (lex "nurse")))))))

(def-test inversion-here-is-the-letter
  "Here is the letter."
  ((cat clause)
   (tense present)
   (inversion yes)
   (topic ((on {^2 partic location})))
   (proc ((type spatial)))
   (partic ((located ((cat common) (lex "letter"))) (location ((cat adv) (lex "here")))))))

(def-test inversion-then-came-the-nurse
  "Then came the nurse."
  ((cat clause)
   (tense past)
   (inversion yes)
   (front-adverbial-1 ((cat adv) (lex "then")))
   (proc ((type material) (effective no) (lex "come")))
   (partic ((agent ((cat common) (animate yes) (gender feminine) (lex "nurse")))))))

(def-test inversion-into-the-garden-came-a-nurse
  "Into the garden came a nurse."
  ((cat clause)
   (tense past)
   (inversion yes)
   (pred-modif ((destination ((cat pp)
                              (prep ((lex "into")))
                              (np ((cat common) (lex "garden")))))))
   (topic ((on {^2 pred-modif destination})))
   (proc ((type material) (effective no) (lex "come")))
   (partic ((agent ((cat common) (definite no) (animate yes) (lex "nurse")))))))

(def-test inversion-in-the-garden-also-stood-a-nurse
  "In the garden also stood a nurse."
  ((cat clause)
   (tense past)
   (inversion yes)
   (circum ((location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))))
   (front-adverbial-1 {^ circum location})
   (focusing-1 ((lex "also") (on {^2 partic agent})))
   (proc ((type material) (effective no) (lex "stand")))
   (partic ((agent ((cat common) (definite no) (animate yes) (lex "nurse")))))))

(def-test inversion-on-the-table-was-only-a-letter
  "On the table was only a letter."
  ((cat clause)
   (tense past)
   (inversion yes)
   (topic ((on {^2 partic location})))
   (focusing-1 ((lex "only") (on {^2 partic located})))
   (proc ((type spatial)))
   (partic ((located ((cat common) (definite no) (lex "letter")))
            (location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))))

(def-test inversion-only-on-the-table-was-a-letter
  "Only on the table was a letter."
  ((cat clause)
   (tense past)
   (inversion yes)
   (topic ((on {^2 partic location})))
   (focusing-1 ((lex "only") (on {^2 partic location})))
   (proc ((type spatial)))
   (partic ((located ((cat common) (definite no) (lex "letter")))
            (location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))))

(def-test inversion-even-on-the-table-was-a-letter
  "Even on the table was a letter."
  ((cat clause)
   (tense past)
   (inversion yes)
   (topic ((on {^2 partic location})))
   (focusing-1 ((lex "even") (on {^2 partic location})))
   (proc ((type spatial)))
   (partic ((located ((cat common) (definite no) (lex "letter")))
            (location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))))

(def-test inversion-only-in-the-garden-stood-a-nurse
  "Only in the garden stood a nurse."
  ((cat clause)
   (tense past)
   (inversion yes)
   (circum ((location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))))
   (front-adverbial-1 {^ circum location})
   (focusing-1 ((lex "only") (on {^2 circum location})))
   (proc ((type material) (effective no) (lex "stand")))
   (partic ((agent ((cat common) (definite no) (animate yes) (lex "nurse")))))))

(def-test inversion-peter-knows-that-on-the-table-was-a-letter
  "Peter knows that on the table was a letter."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (inversion yes)
                         (topic ((on {^2 partic location})))
                         (proc ((type spatial)))
                         (partic ((located ((cat common) (definite no) (lex "letter")))
                                  (location ((cat pp)
                                             (prep ((lex "on")))
                                             (np ((cat common) (lex "table")))))))))))))

(def-test inversion-on-the-table-was-a-letter-and-in-the-garden-stood-a-nurse
  "On the table was a letter and in the garden stood a nurse."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (distinct ~(((cat clause)
                (tense past)
                (inversion yes)
                (topic ((on {^2 partic location})))
                (proc ((type spatial)))
                (partic ((located ((cat common) (definite no) (lex "letter")))
                         (location ((cat pp)
                                    (prep ((lex "on")))
                                    (np ((cat common) (lex "table"))))))))
               ((cat clause)
                (tense past)
                (inversion yes)
                (circum ((location ((cat pp)
                                    (prep ((lex "in")))
                                    (np ((cat common) (lex "garden")))))))
                (front-adverbial-1 {^ circum location})
                (proc ((type material) (effective no) (lex "stand")))
                (partic ((agent ((cat common) (definite no) (animate yes) (lex "nurse"))))))))))

(def-test inversion-in-the-garden-was-seen-a-nurse
  "In the garden was seen a nurse."
  ((cat clause)
   (tense past)
   (focus {^ partic affected})
   (agentless yes)
   (proc ((type material) (lex "see")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat common) (definite no) (animate yes) (lex "nurse")))))
   (inversion yes)
   (circum ((location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))))
   (front-adverbial-1 {^ circum location})))

(def-test inversion-in-the-garden-stood-a-nurse-who-was-tired
  "In the garden stood a nurse who was tired."
  ((cat clause)
   (tense past)
   (inversion yes)
   (circum ((location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))))
   (front-adverbial-1 {^ circum location})
   (proc ((type material) (effective no) (lex "stand")))
   (partic ((agent ((cat common)
                    (definite no)
                    (animate yes)
                    (lex "nurse")
                    (qualifier ((cat clause)
                                (mood relative)
                                (restrictive yes)
                                (tense past)
                                (scope {^ partic carrier})
                                (proc ((type ascriptive)))
                                (partic ((carrier ((cat common)))
                                         (attribute ((cat ap) (lex "tired")))))))))))))

(def-test inversion-saturday-on-the-table-was-the-letter
  "Saturday -- On the table was the letter."
  ((cat clause)
   (tense past)
   (inversion yes)
   (topic ((on {^2 partic location})))
   (circum ((time ((cat date) (day-name ((lex "Saturday"))) (position header)))))
   (proc ((type spatial)))
   (partic ((located ((cat common) (lex "letter")))
            (location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))))

(def-test inversion-on-the-table-a-letter-was
  "On the table, a letter was."
  ((cat clause)
   (tense past)
   (topic ((on {^2 partic location})))
   (proc ((type spatial)))
   (partic ((located ((cat common) (definite no) (lex "letter")))
            (location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))))

(def-test inversion-on-the-table-a-letter-was-no
  "On the table, a letter was."
  ((cat clause)
   (tense past)
   (topic ((on {^2 partic location})))
   (inversion no)
   (proc ((type spatial)))
   (partic ((located ((cat common) (definite no) (lex "letter")))
            (location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))))

(def-test inversion-a-letter-was-on-the-table
  "A letter was on the table."
  ((cat clause)
   (tense past)
   (inversion no)
   (proc ((type spatial)))
   (partic ((located ((cat common) (definite no) (lex "letter")))
            (location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))))

(def-test inversion-a-letter-was-on-the-table-none
  "A letter was on the table."
  ((cat clause)
   (tense past)
   (inversion none)
   (proc ((type spatial)))
   (partic ((located ((cat common) (definite no) (lex "letter")))
            (location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))))

(def-test inversion-refused-place-no-front
  "<fail>"
  ((cat clause)
   (tense past)
   (inversion yes)
   (proc ((type spatial)))
   (partic ((located ((cat common) (definite no) (lex "letter")))
            (location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))))

(def-test inversion-refused-place-pronoun
  "<fail>"
  ((cat clause)
   (tense past)
   (inversion yes)
   (topic ((on {^2 partic location})))
   (proc ((type spatial)))
   (partic ((located ((cat personal-pronoun) (gender neuter)))
            (location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))))

(def-test inversion-refused-place-she
  "<fail>"
  ((cat clause)
   (tense past)
   (inversion yes)
   (topic ((on {^2 partic location})))
   (proc ((type spatial)))
   (partic ((located ((cat personal-pronoun) (gender feminine)))
            (location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))))

(def-test inversion-refused-place-negative
  "<fail>"
  ((cat clause)
   (tense past)
   (polarity negative)
   (inversion yes)
   (topic ((on {^2 partic location})))
   (proc ((type spatial)))
   (partic ((located ((cat common) (definite no) (lex "letter")))
            (location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))))

(def-test inversion-refused-place-tag
  "<fail>"
  ((cat clause)
   (tense past)
   (inversion yes)
   (topic ((on {^2 partic location})))
   (tag yes)
   (proc ((type spatial)))
   (partic ((located ((cat common) (definite no) (lex "letter")))
            (location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))))

(def-test inversion-refused-place-object
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (inversion yes)
   (circum ((location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))))
   (front-adverbial-1 {^ circum location})))

(def-test inversion-refused-place-never
  "<fail>"
  ((cat clause)
   (tense past)
   (inversion yes)
   (topic ((on {^2 partic location})))
   (adverb ((lex "never")))
   (proc ((type spatial)))
   (partic ((located ((cat common) (definite no) (lex "letter")))
            (location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))))

(def-test inversion-refused-place-question
  "<fail>"
  ((cat clause)
   (tense past)
   (inversion yes)
   (topic ((on {^2 partic location})))
   (mood yes-no)
   (proc ((type spatial)))
   (partic ((located ((cat common) (definite no) (lex "letter")))
            (location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))))

(def-test inversion-refused-place-ellipsis
  "<fail>"
  ((cat clause)
   (tense past)
   (inversion yes)
   (topic ((on {^2 partic location})))
   (verb-phrase-ellipsis yes)
   (proc ((type spatial)))
   (partic ((located ((cat common) (definite no) (lex "letter")))
            (location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))))

(def-test inversion-refused-place-cleft
  "<fail>"
  ((cat clause)
   (tense past)
   (inversion yes)
   (cleft ((on {^2 partic location})))
   (proc ((type spatial)))
   (partic ((located ((cat common) (definite no) (lex "letter")))
            (location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))))

(def-test inversion-refused-maybe
  "<fail>"
  ((cat clause)
   (tense past)
   (inversion maybe)
   (topic ((on {^2 partic location})))
   (proc ((type spatial)))
   (partic ((located ((cat common) (definite no) (lex "letter")))
            (location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))))

(def-test inversion-refused-place-time
  "<fail>"
  ((cat clause)
   (tense past)
   (inversion yes)
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))
   (front-adverbial-1 {^ circum time})
   (proc ((type material) (effective no) (lex "stand")))
   (partic ((agent ((cat common) (definite no) (animate yes) (lex "nurse")))))))

(def-test inversion-refused-place-affected
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (inversion yes)
   (topic ((on {^2 partic affected})))))

(def-test inversion-refused-place-attribute
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat ap) (lex "tired")))))
   (inversion yes)
   (topic ((on {^2 partic attribute})))))

(def-test inversion-refused-place-tired-in-garden
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat ap) (lex "tired")))))
   (inversion yes)
   (circum ((location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))))
   (front-adverbial-1 {^ circum location})))

(def-test inversion-refused-place-relater
  "<fail>"
  ((cat clause)
   (tense past)
   (inversion yes)
   (relaters ((time ((cat adv) (lex "however")))))
   (proc ((type spatial)))
   (partic ((located ((cat common) (definite no) (lex "letter")))
            (location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))))

(def-test inversion-refused-place-there
  "<fail>"
  ((cat clause)
   (tense past)
   (inversion yes)
   (circum ((location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))))
   (front-adverbial-1 {^ circum location})
   (proc ((type existential)))
   (partic ((located ((cat common) (definite no) (lex "letter")))))))

(def-test inversion-refused-place-long-distance
  "<fail>"
  ((cat clause)
   (tense present)
   (inversion yes)
   (topic ((on {^2 partic phenomenon partic location})))
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (proc ((type spatial)))
                         (partic ((located ((cat common) (definite no) (lex "letter")))
                                  (location ((cat pp)
                                             (prep ((lex "on")))
                                             (np ((cat common) (lex "table")))))))))))))

(def-test inversion-refused-place-below
  "<fail>"
  ((cat clause)
   (tense present)
   (topic ((on {^2 partic phenomenon partic location})))
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (inversion yes)
                         (proc ((type spatial)))
                         (partic ((located ((cat common) (definite no) (lex "letter")))
                                  (location ((cat pp)
                                             (prep ((lex "on")))
                                             (np ((cat common) (lex "table")))))))))))))

(def-test inversion-refused-place-whether
  "<fail>"
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood bound-nominal-declarative)
                         (binder ((lex "whether")))
                         (tense past)
                         (inversion yes)
                         (topic ((on {^2 partic location})))
                         (proc ((type spatial)))
                         (partic ((located ((cat common) (definite no) (lex "letter")))
                                  (location ((cat pp)
                                             (prep ((lex "on")))
                                             (np ((cat common) (lex "table")))))))))))))

(def-test inversion-refused-place-conjunction
  "<fail>"
  ((cat clause)
   (complex conjunction)
   (inversion yes)
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type spatial)))
                (partic ((located ((cat common) (definite no) (lex "letter")))
                         (location ((cat pp)
                                    (prep ((lex "on")))
                                    (np ((cat common) (lex "table"))))))))
               ((cat clause)
                (tense past)
                (proc ((type spatial)))
                (partic ((located ((cat common) (definite no) (lex "letter")))
                         (location ((cat pp)
                                    (prep ((lex "on")))
                                    (np ((cat common) (lex "table"))))))))))))

(def-test inversion-refused-place-asked-below
  "<fail>"
  ((cat clause)
   (mood wh)
   (tense present)
   (scope {^ partic phenomenon partic located})
   (proc ((type mental) (lex "think")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (inversion yes)
                         (topic ((on {^2 partic location})))
                         (proc ((type spatial)))
                         (partic ((located ((cat common) (definite no) (lex "letter")))
                                  (location ((cat pp)
                                             (prep ((lex "on")))
                                             (np ((cat common) (lex "table")))))))))))))

(def-test inversion-only-this-letter-did-ruth-open
  "Only this letter did Ruth open."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (focusing-1 ((lex "only") (on {^2 partic affected})))))

(def-test inversion-only-this-letter-did-ruth-open-adjacent
  "Only this letter did Ruth open."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (focusing-1 ((lex "only") (on {^2 partic affected}) (place adjacent)))))

(def-test inversion-only-this-letter-did-ruth-open-adverb
  "Only this letter did Ruth open."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common)
                       (distance near)
                       (adverb ((lex "only")))
                       (lex "letter")))))
   (topic ((on {^2 partic affected})))))

(def-test inversion-only-this-letter-did-ruth-not-open
  "Only this letter did Ruth not open."
  ((cat clause)
   (tense past)
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (focusing-1 ((lex "only") (on {^2 partic affected})))))

(def-test inversion-only-this-letter-did-she-not-open
  "Only this letter did she not open."
  ((cat clause)
   (tense past)
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (gender feminine)))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (focusing-1 ((lex "only") (on {^2 partic affected})))))

(def-test inversion-only-this-letter-has-ruth-opened
  "Only this letter has Ruth opened."
  ((cat clause)
   (tense present-perfect)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (focusing-1 ((lex "only") (on {^2 partic affected})))))

(def-test inversion-only-this-letter-has-she-not-opened
  "Only this letter has she not opened."
  ((cat clause)
   (tense present-perfect)
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (gender feminine)))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (focusing-1 ((lex "only") (on {^2 partic affected})))))

(def-test inversion-only-this-letter-will-ruth-open
  "Only this letter will Ruth open."
  ((cat clause)
   (tense future)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (focusing-1 ((lex "only") (on {^2 partic affected})))))

(def-test inversion-only-this-letter-could-ruth-have-opened
  "Only this letter could Ruth have opened."
  ((cat clause)
   (tense past)
   (epistemic-modality "could")
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (focusing-1 ((lex "only") (on {^2 partic affected})))))

(def-test inversion-only-this-letter-is-ruth-opening
  "Only this letter is Ruth opening."
  ((cat clause)
   (tense present-progressive)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (focusing-1 ((lex "only") (on {^2 partic affected})))))

(def-test inversion-only-this-letter-does-ruth-open
  "Only this letter does Ruth open."
  ((cat clause)
   (tense present)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (focusing-1 ((lex "only") (on {^2 partic affected})))))

(def-test inversion-only-this-letter-do-i-open
  "Only this letter do I open."
  ((cat clause)
   (tense present)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (person first) (number singular)))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (focusing-1 ((lex "only") (on {^2 partic affected})))))

(def-test inversion-only-this-letter-did-ruth-open-didnt-she
  "Only this letter did Ruth open, didn't she?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (focusing-1 ((lex "only") (on {^2 partic affected})))))

(def-test inversion-nothing-did-ruth-open
  "Nothing did Ruth open."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat quantified-pronoun) (lex "nothing")))))
   (topic ((on {^2 partic affected})))))

(def-test inversion-no-letter-did-ruth-open
  "No letter did Ruth open."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (total -) (lex "letter")))))
   (topic ((on {^2 partic affected})))))

(def-test inversion-few-of-the-letters-did-ruth-open
  "Few of the letters did Ruth open."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common)
                       (lex "letter")
                       (number plural)
                       (orientation -)
                       (exact no)))))
   (topic ((on {^2 partic affected})))))

(def-test inversion-nothing-did-ruth-open-did-she
  "Nothing did Ruth open, did she?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat quantified-pronoun) (lex "nothing")))))
   (topic ((on {^2 partic affected})))))

(def-test inversion-nobody-did-ruth-see
  "Nobody did Ruth see."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "see")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat quantified-pronoun) (lex "nobody")))))
   (topic ((on {^2 partic affected})))))

(def-test inversion-to-nobody-did-ruth-give-the-letter
  "To nobody did Ruth give the letter."
  ((cat clause)
   (tense past)
   (topic ((on {^2 partic affected})))
   (proc ((type composite) (relation-type possessive) (lex "give")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat quantified-pronoun) (lex "nobody")))
            (possessor {^ affected})
            (possessed ((cat common) (lex "letter")))))))

(def-test inversion-only-to-sam-did-ruth-give-the-letter
  "Only to Sam did Ruth give the letter."
  ((cat clause)
   (tense past)
   (topic ((on {^2 partic affected})))
   (focusing-1 ((lex "only") (on {^2 partic affected})))
   (proc ((type composite) (relation-type possessive) (lex "give")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat proper) (animate yes) (lex "Sam")))
            (possessor {^ affected})
            (possessed ((cat common) (lex "letter")))))))

(def-test inversion-only-sam-did-ruth-give-the-letter
  "Only Sam did Ruth give the letter."
  ((cat clause)
   (tense past)
   (topic ((on {^2 partic affected})))
   (focusing-1 ((lex "only") (on {^2 partic affected})))
   (dative-move yes)
   (proc ((type composite) (relation-type possessive) (lex "give")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat proper) (animate yes) (lex "Sam")))
            (possessor {^ affected})
            (possessed ((cat common) (lex "letter")))))))

(def-test inversion-only-with-this-key-did-ruth-open-this-letter
  "Only with this key did Ruth open this letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 pred-modif instrument})))
   (pred-modif ((instrument ((cat pp)
                             (prep ((lex "with")))
                             (np ((cat common) (distance near) (lex "key")))))))
   (focusing-1 ((lex "only") (on {^2 pred-modif instrument})))))

(def-test inversion-only-this-letter-does-peter-know-that-ruth-opened
  "Only this letter does Peter know that Ruth opened."
  ((cat clause)
   (tense present)
   (topic ((on {^2 partic phenomenon partic affected})))
   (focusing-1 ((lex "only") (on {^2 partic phenomenon partic affected})))
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (distance near) (lex "letter")))))))))))

(def-test inversion-only-this-letter-was-sam-given-by-ruth
  "Only this letter was Sam given by Ruth."
  ((cat clause)
   (tense past)
   (topic ((on {^2 partic possessed})))
   (focus {^ partic affected})
   (focusing-1 ((lex "only") (on {^2 partic possessed})))
   (dative-move yes)
   (proc ((type composite) (relation-type possessive) (lex "give")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat proper) (animate yes) (lex "Sam")))
            (possessor {^ affected})
            (possessed ((cat common) (distance near) (lex "letter")))))))

(def-test inversion-only-on-monday-did-ruth-sleep
  "Only on Monday did Ruth sleep."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))
   (focusing-1 ((lex "only") (on {^2 circum time})))
   (front-adverbial-1 {^ circum time})))

(def-test inversion-only-on-monday-did-ruth-sleep-position
  "Only on Monday did Ruth sleep."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat pp)
                   (position front)
                   (prep ((lex "on")))
                   (np ((cat proper) (lex "Monday")))))))
   (focusing-1 ((lex "only") (on {^2 circum time})))))

(def-test inversion-only-on-monday-did-ruth-sleep-np
  "Only on Monday did Ruth sleep."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))
   (focusing-1 ((lex "only") (on {^2 circum time np})))
   (front-adverbial-1 {^ circum time})))

(def-test inversion-only-on-monday-did-ruth-sleep-in-the-garden
  "Only on Monday did Ruth sleep in the garden."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))))
   (focusing-1 ((lex "only") (on {^2 circum time})))
   (front-adverbial-1 {^ circum time})))

(def-test inversion-only-on-monday-was-ruth-tired
  "Only on Monday was Ruth tired."
  ((cat clause)
   (tense past)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat ap) (lex "tired")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))
   (focusing-1 ((lex "only") (on {^2 circum time})))
   (front-adverbial-1 {^ circum time})))

(def-test inversion-only-then-did-ruth-sleep
  "Only then did Ruth sleep."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat adv) (lex "then")))))
   (focusing-1 ((lex "only") (on {^2 circum time})))
   (front-adverbial-1 {^ circum time})))

(def-test inversion-only-because-the-letter-was-open-did-ruth-sleep
  "Only because the letter was open did Ruth sleep."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((reason ((cat clause)
                     (mood bound-adverbial)
                     (tense past)
                     (binder ((lex "because")))
                     (proc ((type ascriptive)))
                     (partic ((carrier ((cat common) (lex "letter")))
                              (attribute ((cat ap) (lex "open")))))))))
   (focusing-1 ((lex "only") (on {^2 circum reason})))
   (front-adverbial-1 {^ circum reason})))

(def-test inversion-only-on-monday-did-she-sleep
  "Only on Monday did she sleep."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat personal-pronoun) (gender feminine)))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))
   (focusing-1 ((lex "only") (on {^2 circum time})))
   (front-adverbial-1 {^ circum time})))

(def-test inversion-only-on-monday-was-the-letter-opened-by-ruth
  "Only on Monday was the letter opened by Ruth."
  ((cat clause)
   (tense past)
   (focus {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))
   (focusing-1 ((lex "only") (on {^2 circum time})))
   (front-adverbial-1 {^ circum time})))

(def-test inversion-only-on-monday-did-ruth-also-open-this-letter
  "Only on Monday did Ruth also open this letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))
   (focusing-1 ((lex "only") (on {^2 circum time})))
   (front-adverbial-1 {^ circum time})
   (focusing-2 ((lex "also") (on {^2 partic affected})))))

(def-test inversion-in-the-garden-only-on-monday-did-ruth-sleep
  "In the garden, only on Monday did Ruth sleep."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))))
   (focusing-1 ((lex "only") (on {^2 circum time})))
   (front-adverbial-1 {^ circum location})
   (front-adverbial-2 {^ circum time})))

(def-test inversion-however-only-on-monday-did-ruth-sleep
  "However, only on Monday did Ruth sleep."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (relaters ((time ((cat adv) (lex "however")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))
   (focusing-1 ((lex "only") (on {^2 circum time})))
   (front-adverbial-2 {^ circum time})))

(def-test inversion-on-monday-only-this-letter-did-ruth-open
  "On Monday, only this letter did Ruth open."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))
   (front-adverbial-1 {^ circum time})
   (focusing-1 ((lex "only") (on {^2 partic affected})))))

(def-test inversion-at-no-time-did-ruth-open-this-letter
  "At no time did Ruth open this letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (circum ((time ((cat pp)
                   (prep ((lex "at")))
                   (np ((cat common) (total -) (lex "time")))))))
   (front-adverbial-1 {^ circum time})))

(def-test inversion-at-no-time-did-ruth-open-this-letter-did-she
  "At no time did Ruth open this letter, did she?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (circum ((time ((cat pp)
                   (prep ((lex "at")))
                   (np ((cat common) (total -) (lex "time")))))))
   (front-adverbial-1 {^ circum time})))

(def-test inversion-at-no-time-did-ruth-open-this-letter-in-the-garden
  "At no time did Ruth open this letter in the garden."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (circum ((location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))
            (time ((cat pp)
                   (prep ((lex "at")))
                   (np ((cat common) (total -) (lex "time")))))))
   (front-adverbial-1 {^ circum time})))

(def-test inversion-ruth-opened-this-letter-in-the-garden-at-no-time
  "Ruth opened this letter in the garden at no time."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (circum ((location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))
            (time ((cat pp)
                   (prep ((lex "at")))
                   (np ((cat common) (total -) (lex "time")))))))))

(def-test inversion-never-has-ruth-opened-this-letter
  "Never has Ruth opened this letter."
  ((cat clause)
   (tense present-perfect)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (front-adverbial-1 ((cat adv) (lex "never")))))

(def-test inversion-never-has-she-opened-this-letter
  "Never has she opened this letter."
  ((cat clause)
   (tense present-perfect)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (gender feminine)))
            (affected ((cat common) (distance near) (lex "letter")))))
   (front-adverbial-1 ((cat adv) (lex "never")))))

(def-test inversion-never-has-ruth-opened-this-letter-has-she
  "Never has Ruth opened this letter, has she?"
  ((cat clause)
   (tense present-perfect)
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (front-adverbial-1 ((cat adv) (lex "never")))))

(def-test inversion-never-is-ruth-tired
  "Never is Ruth tired."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat ap) (lex "tired")))))
   (front-adverbial-1 ((cat adv) (lex "never")))))

(def-test inversion-never-does-ruth-have-a-letter
  "Never does Ruth have a letter."
  ((cat clause)
   (tense present)
   (front-adverbial-1 ((cat adv) (lex "never")))
   (proc ((type possessive)))
   (partic ((possessor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (possessed ((cat common) (definite no) (lex "letter")))))))

(def-test inversion-rarely-does-ruth-sleep
  "Rarely does Ruth sleep."
  ((cat clause)
   (tense present)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((frequency ((cat adv) (lex "rarely") (position front)))))))

(def-test inversion-rarely-does-ruth-sleep-in-the-garden
  "Rarely does Ruth sleep in the garden."
  ((cat clause)
   (tense present)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))
            (frequency ((cat adv) (lex "rarely") (position front)))))))

(def-test inversion-ruth-sleeps-in-the-garden-rarely
  "Ruth sleeps in the garden rarely."
  ((cat clause)
   (tense present)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))
            (frequency ((cat adv) (lex "rarely")))))))

(def-test inversion-in-the-garden-ruth-sleeps-rarely
  "In the garden, Ruth sleeps rarely."
  ((cat clause)
   (tense present)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))
            (frequency ((cat adv) (lex "rarely")))))
   (front-adverbial-1 {^ circum location})))

(def-test inversion-ruth-sleeps-rarely
  "Ruth sleeps rarely."
  ((cat clause)
   (tense present)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((frequency ((cat adv) (lex "rarely")))))))

(def-test inversion-often-ruth-sleeps
  "Often, Ruth sleeps."
  ((cat clause)
   (tense present)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((frequency ((cat adv) (lex "often") (position front)))))))

(def-test inversion-in-no-garden-did-ruth-sleep
  "In no garden did Ruth sleep."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((location ((cat pp)
                       (prep ((lex "in")))
                       (np ((cat common) (total -) (lex "garden")))))))
   (front-adverbial-1 {^ circum location})))

(def-test inversion-only-in-the-garden-did-ruth-open-this-letter
  "Only in the garden did Ruth open this letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (circum ((location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))))
   (front-adverbial-1 {^ circum location})
   (focusing-1 ((lex "only") (on {^2 circum location})))))

(def-test inversion-only-in-the-garden-did-ruth-open-this-letter-yes
  "Only in the garden did Ruth open this letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (inversion yes)
   (circum ((location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))))
   (front-adverbial-1 {^ circum location})
   (focusing-1 ((lex "only") (on {^2 circum location})))))

(def-test inversion-peter-knows-that-only-this-letter-did-ruth-open
  "Peter knows that only this letter did Ruth open."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (distance near) (lex "letter")))))
                         (topic ((on {^2 partic affected})))
                         (focusing-1 ((lex "only") (on {^2 partic affected})))))))))

(def-test inversion-peter-knows-that-never-has-ruth-opened-this-letter
  "Peter knows that never has Ruth opened this letter."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense present-perfect)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (distance near) (lex "letter")))))
                         (front-adverbial-1 ((cat adv) (lex "never")))))))))

(def-test inversion-ruth-slept-but-only-on-monday-did-peter-sleep
  "Ruth slept but only on Monday did Peter sleep."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "but")))
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter")))))
                (circum ((time ((cat pp)
                                (prep ((lex "on")))
                                (np ((cat proper) (lex "Monday")))))))
                (focusing-1 ((lex "only") (on {^2 circum time})))
                (front-adverbial-1 {^ circum time}))))))

(def-test inversion-only-this-letter-did-ruth-pick-up
  "Only this letter did Ruth pick up."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "pick") (particle "up")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (focusing-1 ((lex "only") (on {^2 partic affected})))))

(def-test inversion-never-has-ruth-opened-this-letter-and-never-has-peter-closed-the-door
  "Never has Ruth opened this letter and never has Peter closed the door."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (distinct ~(((cat clause)
                (tense present-perfect)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")))
                         (affected ((cat common) (distance near) (lex "letter")))))
                (front-adverbial-1 ((cat adv) (lex "never"))))
               ((cat clause)
                (tense present-perfect)
                (proc ((type material) (lex "close")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter")))
                         (affected ((cat common) (lex "door")))))
                (front-adverbial-1 ((cat adv) (lex "never"))))))))

(def-test inversion-only-this-letter-did-ruth
  "Only this letter did Ruth."
  ((cat clause)
   (tense past)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (focusing-1 ((lex "only") (on {^2 partic affected})))))

(def-test inversion-saturday-only-this-letter-did-the-nurse-open
  "Saturday -- Only this letter did the nurse open."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common) (animate yes) (gender feminine) (lex "nurse")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (circum ((time ((cat date) (day-name ((lex "Saturday"))) (position header)))))
   (focusing-1 ((lex "only") (on {^2 partic affected})))))

(def-test inversion-with-no-key-ruth-slept
  "With no key, Ruth slept."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((accompaniment ((cat pp)
                            (position front)
                            (prep ((lex "with")))
                            (np ((cat common) (total -) (lex "key")))))))))

(def-test inversion-in-no-time-ruth-opened-this-letter
  "In no time, Ruth opened this letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (circum ((time ((cat pp)
                   (prep ((lex "in")))
                   (np ((cat common) (total -) (lex "time")))))))
   (front-adverbial-1 {^ circum time})))

(def-test inversion-at-no-time-ruth-opened-this-letter-no
  "At no time, Ruth opened this letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (inversion no)
   (circum ((time ((cat pp)
                   (prep ((lex "at")))
                   (np ((cat common) (total -) (lex "time")))))))
   (front-adverbial-1 {^ circum time})))

(def-test inversion-never-open-the-letter
  "Never open the letter."
  ((cat clause)
   (mood imperative)
   (front-adverbial-1 ((cat adv) (lex "never")))
   (proc ((type material) (lex "open")))
   (partic ((affected ((cat common) (lex "letter")))))))

(def-test inversion-refused-topic-no
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat quantified-pronoun) (lex "nothing")))))
   (topic ((on {^2 partic affected})))
   (inversion no)))

(def-test inversion-refused-just
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (focusing-1 ((lex "just") (on {^2 partic affected})))))

(def-test inversion-refused-question
  "<fail>"
  ((cat clause)
   (tense past)
   (mood yes-no)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))
   (focusing-1 ((lex "only") (on {^2 circum time})))
   (front-adverbial-1 {^ circum time})))

(def-test inversion-refused-never-question
  "<fail>"
  ((cat clause)
   (tense present-perfect)
   (mood yes-no)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (front-adverbial-1 ((cat adv) (lex "never")))))

(def-test inversion-refused-because
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
   (circum ((reason ((cat clause)
                     (tense present-perfect)
                     (mood bound-adverbial)
                     (binder ((lex "because")))
                     (proc ((type material) (lex "open")))
                     (partic ((agent ((cat proper)
                                      (animate yes)
                                      (gender feminine)
                                      (lex "Ruth")))
                              (affected ((cat common) (lex "letter")))))
                     (front-adverbial-1 ((cat adv) (lex "never")))))))))

(def-test inversion-refused-two
  "<fail>"
  ((cat clause)
   (tense present-perfect)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (front-adverbial-1 ((cat adv) (lex "never")))
   (front-adverbial-2 ((cat adv) (lex "rarely")))))

(def-test inversion-refused-not-last
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))))
   (focusing-1 ((lex "only") (on {^2 circum time})))
   (front-adverbial-1 {^ circum time})
   (front-adverbial-2 {^ circum location})))

(def-test inversion-refused-negative-before-topic
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (front-adverbial-1 ((cat adv) (lex "never")))))

(def-test inversion-refused-conjunction
  "<fail>"
  ((cat clause)
   (complex conjunction)
   (front-adverbial-1 ((cat adv) (lex "never")))
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter"))))))))))

(def-test inversion-refused-asked-below
  "<fail>"
  ((cat clause)
   (mood wh)
   (tense present)
   (scope {^ partic phenomenon partic affected})
   (proc ((type mental) (lex "think")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense present-perfect)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (distance near) (lex "letter")))))
                         (front-adverbial-1 ((cat adv) (lex "never")))))))))

(def-test inversion-so-did-peter
  "So did Peter."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
   (focusing-1 ((lex "so") (on {^2 partic agent})))
   (verb-phrase-ellipsis yes)))

(def-test inversion-neither-did-peter
  "Neither did Peter."
  ((cat clause)
   (tense past)
   (polarity negative)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
   (focusing-1 ((lex "so") (on {^2 partic agent})))
   (verb-phrase-ellipsis yes)))

(def-test inversion-neither-did-peter-neither
  "Neither did Peter."
  ((cat clause)
   (tense past)
   (polarity negative)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
   (focusing-1 ((lex "neither") (on {^2 partic agent})))
   (verb-phrase-ellipsis yes)))

(def-test inversion-nor-did-peter
  "Nor did Peter."
  ((cat clause)
   (tense past)
   (polarity negative)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
   (focusing-1 ((lex "nor") (on {^2 partic agent})))
   (verb-phrase-ellipsis yes)))

(def-test inversion-so-does-peter
  "So does Peter."
  ((cat clause)
   (tense present)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
   (focusing-1 ((lex "so") (on {^2 partic agent})))
   (verb-phrase-ellipsis yes)))

(def-test inversion-so-do-i
  "So do I."
  ((cat clause)
   (tense present)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat personal-pronoun) (person first) (number singular)))))
   (focusing-1 ((lex "so") (on {^2 partic agent})))
   (verb-phrase-ellipsis yes)))

(def-test inversion-so-has-she
  "So has she."
  ((cat clause)
   (tense present-perfect)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat personal-pronoun) (gender feminine)))))
   (focusing-1 ((lex "so") (on {^2 partic agent})))
   (verb-phrase-ellipsis yes)))

(def-test inversion-neither-has-she
  "Neither has she."
  ((cat clause)
   (tense present-perfect)
   (polarity negative)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat personal-pronoun) (gender feminine)))))
   (focusing-1 ((lex "so") (on {^2 partic agent})))
   (verb-phrase-ellipsis yes)))

(def-test inversion-so-will-peter
  "So will Peter."
  ((cat clause)
   (tense future)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
   (focusing-1 ((lex "so") (on {^2 partic agent})))
   (verb-phrase-ellipsis yes)))

(def-test inversion-neither-will-peter
  "Neither will Peter."
  ((cat clause)
   (tense future)
   (polarity negative)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
   (focusing-1 ((lex "so") (on {^2 partic agent})))
   (verb-phrase-ellipsis yes)))

(def-test inversion-so-can-peter
  "So can Peter."
  ((cat clause)
   (tense present)
   (epistemic-modality "can")
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
   (focusing-1 ((lex "so") (on {^2 partic agent})))
   (verb-phrase-ellipsis yes)))

(def-test inversion-neither-can-peter
  "Neither can Peter."
  ((cat clause)
   (tense present)
   (epistemic-modality "can")
   (polarity negative)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
   (focusing-1 ((lex "so") (on {^2 partic agent})))
   (verb-phrase-ellipsis yes)))

(def-test inversion-neither-could-peter-have
  "Neither could Peter have."
  ((cat clause)
   (tense past)
   (epistemic-modality "could")
   (polarity negative)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
   (focusing-1 ((lex "so") (on {^2 partic agent})))
   (verb-phrase-ellipsis yes)))

(def-test inversion-so-is-peter
  "So is Peter."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (attribute ((cat ap) (lex "tired")))))
   (verb-phrase-ellipsis yes)
   (focusing-1 ((lex "so") (on {^2 partic carrier})))))

(def-test inversion-so-am-i
  "So am I."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat personal-pronoun) (person first) (number singular)))
            (attribute ((cat ap) (lex "tired")))))
   (verb-phrase-ellipsis yes)
   (focusing-1 ((lex "so") (on {^2 partic carrier})))))

(def-test inversion-neither-are-they
  "Neither are they."
  ((cat clause)
   (tense present)
   (polarity negative)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat personal-pronoun) (number plural)))
            (attribute ((cat ap) (lex "tired")))))
   (verb-phrase-ellipsis yes)
   (focusing-1 ((lex "so") (on {^2 partic carrier})))))

(def-test inversion-so-was-the-letter
  "So was the letter."
  ((cat clause)
   (tense past)
   (focus {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (verb-phrase-ellipsis yes)
   (focusing-1 ((lex "so") (on {^2 partic affected})))))

(def-test inversion-ruth-slept-and-so-did-peter
  "Ruth slept and so did Peter."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter")))))
                (focusing-1 ((lex "so") (on {^2 partic agent})))
                (verb-phrase-ellipsis yes))))))

(def-test inversion-ruth-didnt-sleep-and-neither-did-peter
  "Ruth didn't sleep and neither did Peter."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (distinct ~(((cat clause)
                (tense past)
                (polarity negative)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))))))
               ((cat clause)
                (tense past)
                (polarity negative)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter")))))
                (focusing-1 ((lex "so") (on {^2 partic agent})))
                (verb-phrase-ellipsis yes))))))

(def-test inversion-ruth-is-tired-and-so-is-peter
  "Ruth is tired and so is Peter."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (distinct ~(((cat clause)
                (tense present)
                (proc ((type ascriptive)))
                (partic ((carrier ((cat proper)
                                   (animate yes)
                                   (gender feminine)
                                   (lex "Ruth")))
                         (attribute ((cat ap) (lex "tired"))))))
               ((cat clause)
                (tense present)
                (proc ((type ascriptive)))
                (partic ((carrier ((cat proper)
                                   (animate yes)
                                   (gender masculine)
                                   (lex "Peter")))
                         (attribute ((cat ap) (lex "tired")))))
                (verb-phrase-ellipsis yes)
                (focusing-1 ((lex "so") (on {^2 partic carrier}))))))))

(def-test inversion-ruth-opened-the-letter-and-so-did-peter
  "Ruth opened the letter and so did Peter."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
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
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter")))
                         (affected ((cat common) (lex "letter")))))
                (verb-phrase-ellipsis yes)
                (focusing-1 ((lex "so") (on {^2 partic agent}))))))))

(def-test inversion-so-did-peter-on-monday
  "So did Peter on Monday."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
   (focusing-1 ((lex "so") (on {^2 partic agent})))
   (verb-phrase-ellipsis yes)
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))))

(def-test inversion-so-did-ruth-and-peter
  "So did Ruth and Peter."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper)
                    (complex conjunction)
                    (distinct ~(((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))
                                ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter"))))))))
   (focusing-1 ((lex "so") (on {^2 partic agent})))
   (verb-phrase-ellipsis yes)))

(def-test inversion-peter-knows-that-so-did-ruth
  "Peter knows that so did Ruth."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (proc ((type material) (effective no) (lex "sleep")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))))
                         (focusing-1 ((lex "so") (on {^2 partic agent})))
                         (verb-phrase-ellipsis yes)))))))

(def-test inversion-so-did-peter-didnt-he
  "So did Peter, didn't he?"
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
   (focusing-1 ((lex "so") (on {^2 partic agent})))
   (verb-phrase-ellipsis yes)
   (tag yes)))

(def-test inversion-neither-did-peter-did-he
  "Neither did Peter, did he?"
  ((cat clause)
   (tense past)
   (polarity negative)
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
   (focusing-1 ((lex "so") (on {^2 partic agent})))
   (verb-phrase-ellipsis yes)))

(def-test inversion-however-so-did-peter
  "However, so did Peter."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
   (focusing-1 ((lex "so") (on {^2 partic agent})))
   (verb-phrase-ellipsis yes)
   (relaters ((time ((cat adv) (lex "however")))))))

(def-test inversion-saturday-so-did-the-nurse
  "Saturday -- So did the nurse."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat common) (animate yes) (gender feminine) (lex "nurse")))))
   (focusing-1 ((lex "so") (on {^2 partic agent})))
   (verb-phrase-ellipsis yes)
   (circum ((time ((cat date) (day-name ((lex "Saturday"))) (position header)))))))

(def-test inversion-refused-so-no-ellipsis
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
   (focusing-1 ((lex "so") (on {^2 partic agent})))))

(def-test inversion-refused-so-object
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat common) (lex "letter")))))
   (verb-phrase-ellipsis yes)
   (focusing-1 ((lex "so") (on {^2 partic affected})))))

(def-test inversion-refused-neither-positive
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
   (focusing-1 ((lex "neither") (on {^2 partic agent})))
   (verb-phrase-ellipsis yes)))

(def-test inversion-refused-nor-positive
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
   (focusing-1 ((lex "nor") (on {^2 partic agent})))
   (verb-phrase-ellipsis yes)))

(def-test inversion-refused-so-question
  "<fail>"
  ((cat clause)
   (tense past)
   (mood yes-no)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
   (focusing-1 ((lex "so") (on {^2 partic agent})))
   (verb-phrase-ellipsis yes)))

(def-test inversion-refused-so-topic
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (verb-phrase-ellipsis yes)
   (focusing-1 ((lex "so") (on {^2 partic agent})))))

(def-test inversion-refused-so-place
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
   (verb-phrase-ellipsis yes)
   (focusing-1 ((lex "so") (on {^2 partic agent}) (place medial)))))

(def-test inversion-refused-so-infinitive
  "<fail>"
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "want")))
   (partic ((processor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (phenomenon ((cat clause)
                         (verb-phrase-ellipsis yes)
                         (focusing-1 ((lex "so") (on {^2 partic agent})))
                         (mood to-infinitive)
                         (controlled {^ partic agent})
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((index {^4 processor index})))
                                  (affected ((cat common) (lex "letter")))))))))))

(def-test inversion-refused-so-no
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
   (focusing-1 ((lex "so") (on {^2 partic agent})))
   (verb-phrase-ellipsis yes)
   (inversion no)))

(def-test inversion-refused-so-whether
  "<fail>"
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood bound-nominal-declarative)
                         (binder ((lex "whether")))
                         (tense past)
                         (proc ((type material) (effective no) (lex "sleep")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender masculine)
                                          (lex "Peter")))))
                         (focusing-1 ((lex "so") (on {^2 partic agent})))
                         (verb-phrase-ellipsis yes)))))))

(def-test inversion-refused-so-twice
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
   (focusing-1 ((lex "so") (on {^2 partic agent})))
   (verb-phrase-ellipsis yes)
   (focusing-2 ((lex "so") (on {^2 partic agent})))))

(def-test inversion-refused-so-too
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
   (focusing-1 ((lex "so") (on {^2 partic agent})))
   (verb-phrase-ellipsis yes)
   (focusing-2 ((lex "too") (on {^2 partic agent})))))

(def-test inversion-refused-so-also
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
   (focusing-1 ((lex "so") (on {^2 partic agent})))
   (verb-phrase-ellipsis yes)
   (circum ((addition ((cat adv) (lex "too")))))))

(def-test inversion-in-the-garden-stood-up-a-nurse
  "In the garden stood up a nurse."
  ((cat clause)
   (tense past)
   (inversion yes)
   (circum ((location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))))
   (front-adverbial-1 {^ circum location})
   (proc ((type material) (effective no) (lex "stand") (particle "up")))
   (partic ((agent ((cat common) (definite no) (animate yes) (lex "nurse")))))))

(def-test inversion-on-the-table-was-still-a-letter
  "On the table was still a letter."
  ((cat clause)
   (tense past)
   (inversion yes)
   (topic ((on {^2 partic location})))
   (adverb ((lex "still")))
   (proc ((type spatial)))
   (partic ((located ((cat common) (definite no) (lex "letter")))
            (location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))))

(def-test inversion-in-the-garden-stood-quietly-a-nurse
  "In the garden stood quietly a nurse."
  ((cat clause)
   (tense past)
   (inversion yes)
   (circum ((location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))))
   (front-adverbial-1 {^ circum location})
   (post-adverb ((lex "quietly")))
   (proc ((type material) (effective no) (lex "stand")))
   (partic ((agent ((cat common) (definite no) (animate yes) (lex "nurse")))))))

(def-test inversion-on-the-table-has-to-be-a-letter
  "On the table has to be a letter."
  ((cat clause)
   (tense present)
   (epistemic-modality "has to")
   (inversion yes)
   (topic ((on {^2 partic location})))
   (proc ((type spatial)))
   (partic ((located ((cat common) (definite no) (lex "letter")))
            (location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))))

(def-test inversion-never-does-ruth-have-to-open-this-letter
  "Never does Ruth have to open this letter."
  ((cat clause)
   (tense present)
   (deontic-modality "has to")
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (front-adverbial-1 ((cat adv) (lex "never")))))

(def-test inversion-so-does-peter-has-to
  "So does Peter."
  ((cat clause)
   (tense present)
   (deontic-modality "has to")
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
   (focusing-1 ((lex "so") (on {^2 partic agent})))
   (verb-phrase-ellipsis yes)))

(def-test inversion-refused-never-cleft
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (front-adverbial-1 ((cat adv) (lex "never")))
   (cleft ((on {^2 partic agent})))))

(def-test inversion-never-was-there-a-letter
  "Never was there a letter."
  ((cat clause)
   (tense past)
   (front-adverbial-1 ((cat adv) (lex "never")))
   (proc ((type existential)))
   (partic ((located ((cat common) (definite no) (lex "letter")))))))

(def-test inversion-not-until-monday-did-ruth-sleep
  "Not until Monday did Ruth sleep."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat pp)
                   (prep ((lex "until") (adverb ((lex "not")))))
                   (np ((cat proper) (lex "Monday")))))))
   (front-adverbial-1 {^ circum time})))

(def-test inversion-hardly-ever-has-ruth-opened-this-letter
  "Hardly ever has Ruth opened this letter."
  ((cat clause)
   (tense present-perfect)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (front-adverbial-1 ((cat adv) (lex "hardly ever")))))

(def-test inversion-no-doubt-ruth-opened-this-letter
  "No doubt Ruth opened this letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (front-adverbial-1 ((cat adv) (lex "no doubt")))))

(def-test inversion-only-that-ruth-opened-this-letter-does-peter-know
  "Only that Ruth opened this letter does Peter know."
  ((cat clause)
   (tense present)
   (topic ((on {^2 partic phenomenon})))
   (focusing-1 ((lex "only") (on {^2 partic phenomenon})))
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (distance near) (lex "letter")))))))))))

(def-test inversion-refused-only-no-that
  "<fail>"
  ((cat clause)
   (tense present)
   (topic ((on {^2 partic phenomenon})))
   (focusing-1 ((lex "only") (on {^2 partic phenomenon})))
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood bound-nominal-declarative)
                         (binder ((lex "")))
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (distance near) (lex "letter")))))))))))

(def-test inversion-never-does-ruth-want-to-open-the-letter
  "Never does Ruth want to open the letter."
  ((cat clause)
   (tense present)
   (front-adverbial-1 ((cat adv) (lex "never")))
   (proc ((type mental) (lex "want")))
   (partic ((processor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (phenomenon ((cat clause)
                         (mood to-infinitive)
                         (controlled {^ partic agent})
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((index {^4 processor index})))
                                  (affected ((cat common) (lex "letter")))))))))))

(def-test inversion-ruth-wants-never-to-open-the-letter
  "Ruth wants never to open the letter."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "want")))
   (partic ((processor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (phenomenon ((cat clause)
                         (front-adverbial-1 ((cat adv) (lex "never")))
                         (mood to-infinitive)
                         (controlled {^ partic agent})
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((index {^4 processor index})))
                                  (affected ((cat common) (lex "letter")))))))))))

(def-test inversion-only-this-letter-did-ruth-even-open
  "Only this letter did Ruth even open."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (focusing-1 ((lex "only") (on {^2 partic affected})))
   (focusing-2 ((lex "even") (on {^2 proc})))))

(def-test inversion-peter-said-so-did-ruth
  "Peter said, ``So did Ruth.''"
  ((cat clause)
   (tense past)
   (proc ((type mental) (lex "say")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood declarative)
                         (quoted yes)
                         (tense past)
                         (proc ((type material) (effective no) (lex "sleep")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))))
                         (focusing-1 ((lex "so") (on {^2 partic agent})))
                         (verb-phrase-ellipsis yes)))))))

(def-test inversion-did-ruth-open-the-letter-in-the-garden-at-no-time
  "Did Ruth open the letter in the garden at no time?"
  ((cat clause)
   (tense past)
   (mood yes-no)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (circum ((location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))
            (time ((cat pp)
                   (prep ((lex "at")))
                   (np ((cat common) (total -) (lex "time")))))))))

(def-test inversion-peter-knows-whether-ruth-opened-the-letter-in-the-garden-at-no-time
  "Peter knows whether Ruth opened the letter in the garden at no time."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood bound-nominal-declarative)
                         (binder ((lex "whether")))
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (lex "letter")))))
                         (circum ((location ((cat pp)
                                             (prep ((lex "in")))
                                             (np ((cat common) (lex "garden")))))
                                  (time ((cat pp)
                                         (prep ((lex "at")))
                                         (np ((cat common) (total -) (lex "time")))))))))))))

(def-test inversion-refused-relater-after
  "<fail>"
  ((cat clause)
   (tense present-perfect)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (front-adverbial-1 ((cat adv) (lex "never")))
   (relaters ((time ((cat adv) (lex "however")))))))

(def-test inversion-refused-place-by
  "<fail>"
  ((cat clause)
   (tense past)
   (focus {^ partic affected})
   (proc ((type material) (lex "see")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat common) (definite no) (animate yes) (lex "nurse")))))
   (inversion yes)
   (circum ((location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))))
   (front-adverbial-1 {^ circum location})))

(def-test inversion-ruth-slept-so-did-peter-and-so-did-i
  "Ruth slept, so did Peter and so did I."
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter")))))
                (focusing-1 ((lex "so") (on {^2 partic agent})))
                (verb-phrase-ellipsis yes))
               ((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat personal-pronoun) (person first) (number singular)))))
                (focusing-1 ((lex "so") (on {^2 partic agent})))
                (verb-phrase-ellipsis yes))))))

(def-test inversion-refused-so-missing
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
   (focusing-1 ((lex "so") (on {^2 partic nosuch})))
   (verb-phrase-ellipsis yes)))

;; ============================================================
;; MODALS OF SEVERAL WORDS
;; ============================================================
;; In a question and with inversion only the auxiliary is before the subject: Does Ruth have to open the letter?  Is Ruth
;; going to open the letter?  In the negative, not follows the auxiliary: Ruth doesn't have to open the letter.  See modal-around-subject in code/verb-group.lisp.

(def-test modal-does-ruth-have-to-open-the-letter
  "Does Ruth have to open the letter?"
  ((cat clause)
   (mood yes-no)
   (tense present)
   (deontic-modality "has to")
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-does-ruth-have-to-open-the-letter-epistemic
  "Does Ruth have to open the letter?"
  ((cat clause)
   (mood yes-no)
   (tense present)
   (epistemic-modality "has to")
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-is-ruth-going-to-open-the-letter
  "Is Ruth going to open the letter?"
  ((cat clause)
   (mood yes-no)
   (tense present)
   (epistemic-modality "is going to")
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-do-you-have-to-open-the-letter
  "Do you have to open the letter?"
  ((cat clause)
   (mood yes-no)
   (tense present)
   (deontic-modality "have to")
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (person second)))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-did-ruth-have-to-open-the-letter
  "Did Ruth have to open the letter?"
  ((cat clause)
   (mood yes-no)
   (tense present)
   (deontic-modality "had to")
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-has-ruth-got-to-open-the-letter
  "Has Ruth got to open the letter?"
  ((cat clause)
   (mood yes-no)
   (tense present)
   (deontic-modality "has got to")
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-ought-ruth-to-open-the-letter
  "Ought Ruth to open the letter?"
  ((cat clause)
   (mood yes-no)
   (tense present)
   (deontic-modality "ought to")
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-had-ruth-better-open-the-letter
  "Had Ruth better open the letter?"
  ((cat clause)
   (mood yes-no)
   (tense present)
   (deontic-modality "had better")
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-did-ruth-use-to-open-the-letter
  "Did Ruth use to open the letter?"
  ((cat clause)
   (mood yes-no)
   (tense present)
   (epistemic-modality "used to")
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-would-ruth-rather-open-the-letter
  "Would Ruth rather open the letter?"
  ((cat clause)
   (mood yes-no)
   (tense present)
   (epistemic-modality "would rather")
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-does-ruth-need-to-open-the-letter
  "Does Ruth need to open the letter?"
  ((cat clause)
   (mood yes-no)
   (tense present)
   (deontic-modality "needs to")
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-will-ruth-have-to-open-the-letter
  "Will Ruth have to open the letter?"
  ((cat clause)
   (mood yes-no)
   (tense present)
   (deontic-modality "will have to")
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-is-ruth-able-to-open-the-letter
  "Is Ruth able to open the letter?"
  ((cat clause)
   (mood yes-no)
   (tense present)
   (epistemic-modality "is able to")
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-must-ruth-open-the-letter
  "Must Ruth open the letter?"
  ((cat clause)
   (mood yes-no)
   (tense present)
   (deontic-modality "must")
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-doesnt-ruth-have-to-open-the-letter
  "Doesn't Ruth have to open the letter?"
  ((cat clause)
   (mood yes-no)
   (tense present)
   (deontic-modality "has to")
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-does-not-ruth-have-to-open-the-letter
  "Does not Ruth have to open the letter?"
  ((cat clause)
   (mood yes-no)
   (tense present)
   (deontic-modality "has to")
   (polarity negative)
   (formality formal)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-isnt-ruth-going-to-open-the-letter
  "Isn't Ruth going to open the letter?"
  ((cat clause)
   (mood yes-no)
   (tense present)
   (epistemic-modality "is going to")
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-what-does-ruth-have-to-open
  "What does Ruth have to open?"
  ((cat clause)
   (mood wh)
   (scope {^ partic affected})
   (tense present)
   (deontic-modality "has to")
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-whats-ruth-going-to-open
  "What's Ruth going to open?"
  ((cat clause)
   (mood wh)
   (scope {^ partic affected})
   (tense present)
   (epistemic-modality "is going to")
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-what-isnt-ruth-going-to-open
  "What isn't Ruth going to open?"
  ((cat clause)
   (mood wh)
   (scope {^ partic affected})
   (tense present)
   (epistemic-modality "is going to")
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-who-has-to-open-the-letter
  "Who has to open the letter?"
  ((cat clause)
   (mood wh)
   (scope {^ partic agent})
   (tense present)
   (deontic-modality "has to")
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-who-is-going-to-open-the-letter
  "Who is going to open the letter?"
  ((cat clause)
   (mood wh)
   (scope {^ partic agent})
   (tense present)
   (epistemic-modality "is going to")
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-who-has-to-always-open-the-letter
  "Who has to always open the letter?"
  ((cat clause)
   (mood wh)
   (scope {^ partic agent})
   (tense present)
   (deontic-modality "has to")
   (adverb ((lex "always")))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-when-does-ruth-have-to-open-the-letter
  "When does Ruth have to open the letter?"
  ((cat clause)
   (mood wh)
   (scope {^ circum time})
   (tense present)
   (deontic-modality "has to")
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))))

(def-test modal-why-does-ruth-have-to-open-the-letter
  "Why does Ruth have to open the letter?"
  ((cat clause)
   (mood wh)
   (scope {^ circum reason})
   (tense present)
   (deontic-modality "has to")
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (circum ((reason ((cat clause)
                     (mood bound-adverbial)
                     (tense past)
                     (binder ((lex "because")))
                     (proc ((type ascriptive)))
                     (partic ((carrier ((cat common) (lex "letter")))
                              (attribute ((cat ap) (lex "open")))))))))))

(def-test modal-does-ruth-always-have-to-open-the-letter
  "Does Ruth always have to open the letter?"
  ((cat clause)
   (mood yes-no)
   (tense present)
   (deontic-modality "has to")
   (adverb ((lex "always")))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-does-only-ruth-have-to-open-the-letter
  "Does only Ruth have to open the letter?"
  ((cat clause)
   (mood yes-no)
   (tense present)
   (deontic-modality "has to")
   (focusing-1 ((lex "only") (on {^2 partic agent})))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-does-ruth-just-have-to-open-the-letter
  "Does Ruth just have to open the letter?"
  ((cat clause)
   (mood yes-no)
   (tense present)
   (deontic-modality "has to")
   (focusing-1 ((lex "just") (on {^2 proc})))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-does-ruth-only-have-to-open-the-letter
  "Does Ruth only have to open the letter?"
  ((cat clause)
   (mood yes-no)
   (tense present)
   (deontic-modality "has to")
   (focusing-1 ((lex "only") (on {^2 partic affected})))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-does-ruth-have-to-have-opened-the-letter
  "Does Ruth have to have opened the letter?"
  ((cat clause)
   (mood yes-no)
   (tense past)
   (deontic-modality "has to")
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-does-ruth-have-to-be-opening-the-letter
  "Does Ruth have to be opening the letter?"
  ((cat clause)
   (mood yes-no)
   (tense present-progressive)
   (deontic-modality "has to")
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-is-the-letter-going-to-be-opened-by-ruth
  "Is the letter going to be opened by Ruth?"
  ((cat clause)
   (mood yes-no)
   (tense present)
   (epistemic-modality "is going to")
   (focus {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-does-the-letter-have-to-have-been-opened-by-ruth
  "Does the letter have to have been opened by Ruth?"
  ((cat clause)
   (mood yes-no)
   (tense past)
   (focus {^ partic affected})
   (deontic-modality "has to")
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-what-does-ruth-have-to-be-opening
  "What does Ruth have to be opening?"
  ((cat clause)
   (mood wh)
   (scope {^ partic affected})
   (tense present-progressive)
   (deontic-modality "has to")
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-what-is-going-to-be-opened-by-ruth
  "What is going to be opened by Ruth?"
  ((cat clause)
   (mood wh)
   (scope {^ partic affected})
   (tense present)
   (epistemic-modality "is going to")
   (focus {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-is-ruth-going-to-be-tired
  "Is Ruth going to be tired?"
  ((cat clause)
   (mood yes-no)
   (tense present)
   (epistemic-modality "is going to")
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat ap) (lex "tired")))))))

(def-test modal-does-ruth-have-to-be-tired
  "Does Ruth have to be tired?"
  ((cat clause)
   (mood yes-no)
   (tense present)
   (deontic-modality "has to")
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat ap) (lex "tired")))))))

(def-test modal-is-there-going-to-be-a-letter
  "Is there going to be a letter?"
  ((cat clause)
   (mood yes-no)
   (tense present)
   (epistemic-modality "is going to")
   (proc ((type existential)))
   (partic ((located ((cat common) (definite no) (lex "letter")))))))

(def-test modal-does-ruth-have-to-have-a-letter
  "Does Ruth have to have a letter?"
  ((cat clause)
   (mood yes-no)
   (tense present)
   (deontic-modality "has to")
   (proc ((type possessive)))
   (partic ((possessor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (possessed ((cat common) (definite no) (lex "letter")))))))

(def-test modal-does-ruth-have-to
  "Does Ruth have to?"
  ((cat clause)
   (mood yes-no)
   (tense present)
   (deontic-modality "has to")
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-is-ruth-going-to
  "Is Ruth going to?"
  ((cat clause)
   (mood yes-no)
   (tense present)
   (epistemic-modality "is going to")
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-who-has-to
  "Who has to?"
  ((cat clause)
   (mood wh)
   (scope {^ partic agent})
   (tense present)
   (deontic-modality "has to")
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-so-does-peter
  "So does Peter."
  ((cat clause)
   (tense present)
   (deontic-modality "has to")
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
   (focusing-1 ((lex "so") (on {^2 partic agent})))
   (verb-phrase-ellipsis yes)))

(def-test modal-so-is-peter
  "So is Peter."
  ((cat clause)
   (tense present)
   (epistemic-modality "is going to")
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
   (focusing-1 ((lex "so") (on {^2 partic agent})))
   (verb-phrase-ellipsis yes)))

(def-test modal-neither-does-peter
  "Neither does Peter."
  ((cat clause)
   (tense present)
   (deontic-modality "has to")
   (polarity negative)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
   (focusing-1 ((lex "so") (on {^2 partic agent})))
   (verb-phrase-ellipsis yes)))

(def-test modal-neither-is-peter
  "Neither is Peter."
  ((cat clause)
   (tense present)
   (epistemic-modality "is going to")
   (polarity negative)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
   (focusing-1 ((lex "so") (on {^2 partic agent})))
   (verb-phrase-ellipsis yes)))

(def-test modal-so-had-peter
  "So had Peter."
  ((cat clause)
   (tense present)
   (deontic-modality "had better")
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
   (focusing-1 ((lex "so") (on {^2 partic agent})))
   (verb-phrase-ellipsis yes)))

(def-test modal-ruth-has-to-open-the-letter-and-so-does-peter
  "Ruth has to open the letter and so does Peter."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (distinct ~(((cat clause)
                (tense present)
                (deontic-modality "has to")
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (tense present)
                (deontic-modality "has to")
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter")))
                         (affected ((cat common) (lex "letter")))))
                (verb-phrase-ellipsis yes)
                (focusing-1 ((lex "so") (on {^2 partic agent}))))))))

(def-test modal-ruth-is-going-to-open-the-letter-and-so-is-peter
  "Ruth is going to open the letter and so is Peter."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (distinct ~(((cat clause)
                (tense present)
                (epistemic-modality "is going to")
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (tense present)
                (epistemic-modality "is going to")
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter")))
                         (affected ((cat common) (lex "letter")))))
                (verb-phrase-ellipsis yes)
                (focusing-1 ((lex "so") (on {^2 partic agent}))))))))

(def-test modal-never-does-ruth-have-to-open-the-letter
  "Never does Ruth have to open the letter."
  ((cat clause)
   (tense present)
   (deontic-modality "has to")
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (front-adverbial-1 ((cat adv) (lex "never")))))

(def-test modal-never-is-ruth-going-to-open-the-letter
  "Never is Ruth going to open the letter."
  ((cat clause)
   (tense present)
   (epistemic-modality "is going to")
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (front-adverbial-1 ((cat adv) (lex "never")))))

(def-test modal-only-this-letter-does-ruth-have-to-open
  "Only this letter does Ruth have to open."
  ((cat clause)
   (tense present)
   (deontic-modality "has to")
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (focusing-1 ((lex "only") (on {^2 partic affected})))))

(def-test modal-only-this-letter-does-ruth-have-to
  "Only this letter does Ruth have to."
  ((cat clause)
   (tense present)
   (deontic-modality "has to")
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (focusing-1 ((lex "only") (on {^2 partic affected})))))

(def-test modal-never-does-ruth-have-to-open-the-letter-does-she
  "Never does Ruth have to open the letter, does she?"
  ((cat clause)
   (tense present)
   (deontic-modality "has to")
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (front-adverbial-1 ((cat adv) (lex "never")))
   (tag yes)))

(def-test modal-only-this-letter-does-ruth-not-have-to-open
  "Only this letter does Ruth not have to open."
  ((cat clause)
   (tense present)
   (deontic-modality "has to")
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (focusing-1 ((lex "only") (on {^2 partic affected})))))

(def-test modal-peter-knows-that-never-does-ruth-have-to-open-the-letter
  "Peter knows that never does Ruth have to open the letter."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense present)
                         (deontic-modality "has to")
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (lex "letter")))))
                         (front-adverbial-1 ((cat adv) (lex "never")))))))))

(def-test modal-peter-knows-whether-ruth-has-to-open-the-letter
  "Peter knows whether Ruth has to open the letter."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood bound-nominal-declarative)
                         (binder ((lex "whether")))
                         (tense present)
                         (deontic-modality "has to")
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (lex "letter")))))))))))

(def-test modal-does-ruth-have-to-open-the-letter-and-does-peter-have-to-open-it
  "Does Ruth have to open the letter and does Peter have to open it?"
  ((cat clause)
   (complex conjunction)
   (mood yes-no)
   (distinct ~(((cat clause)
                (mood yes-no)
                (tense present)
                (deontic-modality "has to")
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (mood yes-no)
                (tense present)
                (deontic-modality "has to")
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter")))
                         (affected ((cat personal-pronoun) (gender neuter))))))))))

(def-test modal-does-ruth-have-to-pick-the-letter-up
  "Does Ruth have to pick the letter up?"
  ((cat clause)
   (mood yes-no)
   (tense present)
   (deontic-modality "has to")
   (proc ((type material) (lex "pick") (particle "up")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-does-ruth-have-to-open-the-letter-insistence
  "Does Ruth have to open the letter?"
  ((cat clause)
   (mood yes-no)
   (tense present)
   (deontic-modality "has to")
   (insistence yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-ruth-has-to-open-the-letter-doesnt-she
  "Ruth has to open the letter, doesn't she?"
  ((cat clause)
   (tense present)
   (deontic-modality "has to")
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-ruth-is-going-to-open-the-letter-isnt-she
  "Ruth is going to open the letter, isn't she?"
  ((cat clause)
   (tense present)
   (epistemic-modality "is going to")
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-ruth-ought-to-open-the-letter-shouldnt-she
  "Ruth ought to open the letter, shouldn't she?"
  ((cat clause)
   (tense present)
   (deontic-modality "ought to")
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-is-it-ruth-who-has-to-open-the-letter
  "Is it Ruth who has to open the letter?"
  ((cat clause)
   (mood yes-no)
   (tense present)
   (deontic-modality "has to")
   (cleft ((on {^2 partic agent})))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-what-does-peter-have-to-know-ruth-opened
  "What does Peter have to know Ruth opened?"
  ((cat clause)
   (tense present)
   (deontic-modality "has to")
   (mood wh)
   (scope {^ partic phenomenon partic affected})
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (lex "letter")))))))))))

(def-test modal-who-does-peter-have-to-know-opened-the-letter
  "Who does Peter have to know opened the letter?"
  ((cat clause)
   (tense present)
   (deontic-modality "has to")
   (mood wh)
   (scope {^ partic phenomenon partic agent})
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood bound-nominal-declarative)
                         (binder ((lex "")))
                         (tense past)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (lex "letter")))))))))))

(def-test modal-does-ruth-have-to-open-the-letter-and-close-the-door
  "Does Ruth have to open the letter and close the door?"
  ((cat clause)
   (complex conjunction)
   (mood yes-no)
   (distinct ~(((cat clause)
                (mood yes-no)
                (tense present)
                (deontic-modality "has to")
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept r)))))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (mood yes-no)
                (tense present)
                (deontic-modality "has to")
                (proc ((type material) (lex "close")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept r)))))
                         (affected ((cat common) (lex "door"))))))))))

(def-test modal-must-ruth-open-the-letter-and-close-the-door
  "Must Ruth open the letter and close the door?"
  ((cat clause)
   (complex conjunction)
   (mood yes-no)
   (distinct ~(((cat clause)
                (mood yes-no)
                (tense present)
                (deontic-modality "must")
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept r)))))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (mood yes-no)
                (tense present)
                (deontic-modality "must")
                (proc ((type material) (lex "close")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept r)))))
                         (affected ((cat common) (lex "door"))))))))))

(def-test modal-is-ruth-going-to-open-the-letter-and-close-the-door
  "Is Ruth going to open the letter and close the door?"
  ((cat clause)
   (complex conjunction)
   (mood yes-no)
   (distinct ~(((cat clause)
                (mood yes-no)
                (tense present)
                (epistemic-modality "is going to")
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept r)))))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (mood yes-no)
                (tense present)
                (epistemic-modality "is going to")
                (proc ((type material) (lex "close")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept r)))))
                         (affected ((cat common) (lex "door"))))))))))

(def-test modal-does-ruth-have-to-open-the-letter-and-need-to-close-the-door
  "Does Ruth have to open the letter and need to close the door?"
  ((cat clause)
   (complex conjunction)
   (mood yes-no)
   (distinct ~(((cat clause)
                (mood yes-no)
                (tense present)
                (deontic-modality "has to")
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept r)))))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (mood yes-no)
                (tense present)
                (deontic-modality "needs to")
                (proc ((type material) (lex "close")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept r)))))
                         (affected ((cat common) (lex "door"))))))))))

(def-test modal-does-ruth-have-to-open-the-letter-and-does-ruth-close-the-door
  "Does Ruth have to open the letter and does Ruth close the door?"
  ((cat clause)
   (complex conjunction)
   (mood yes-no)
   (distinct ~(((cat clause)
                (mood yes-no)
                (tense present)
                (deontic-modality "has to")
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept r)))))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (mood yes-no)
                (tense present)
                (proc ((type material) (lex "close")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept r)))))
                         (affected ((cat common) (lex "door"))))))))))

(def-test modal-does-ruth-open-the-letter-and-does-ruth-have-to-close-the-door
  "Does Ruth open the letter and does Ruth have to close the door?"
  ((cat clause)
   (complex conjunction)
   (mood yes-no)
   (distinct ~(((cat clause)
                (mood yes-no)
                (tense present)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept r)))))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (mood yes-no)
                (tense present)
                (deontic-modality "has to")
                (proc ((type material) (lex "close")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept r)))))
                         (affected ((cat common) (lex "door"))))))))))

(def-test modal-must-ruth-open-the-letter-and-does-ruth-close-the-door
  "Must Ruth open the letter and does Ruth close the door?"
  ((cat clause)
   (complex conjunction)
   (mood yes-no)
   (distinct ~(((cat clause)
                (mood yes-no)
                (tense present)
                (deontic-modality "must")
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept r)))))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (mood yes-no)
                (tense present)
                (proc ((type material) (lex "close")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept r)))))
                         (affected ((cat common) (lex "door"))))))))))

(def-test modal-does-ruth-have-to-open-the-letter-and-is-ruth-going-to-close-the-door
  "Does Ruth have to open the letter and is Ruth going to close the door?"
  ((cat clause)
   (complex conjunction)
   (mood yes-no)
   (distinct ~(((cat clause)
                (mood yes-no)
                (tense present)
                (deontic-modality "has to")
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept r)))))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (mood yes-no)
                (tense present)
                (epistemic-modality "is going to")
                (proc ((type material) (lex "close")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept r)))))
                         (affected ((cat common) (lex "door"))))))))))

(def-test modal-does-ruth-have-to-open-the-letter-and-the-door
  "Does Ruth have to open the letter and the door?"
  ((cat clause)
   (complex conjunction)
   (mood yes-no)
   (distinct ~(((cat clause)
                (mood yes-no)
                (tense present)
                (deontic-modality "has to")
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept r)))))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (mood yes-no)
                (tense present)
                (deontic-modality "has to")
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept r)))))
                         (affected ((cat common) (lex "door"))))))))))

(def-test modal-does-ruth-have-to-open-the-letter-and-peter-the-door
  "Does Ruth have to open the letter and Peter the door?"
  ((cat clause)
   (complex conjunction)
   (mood yes-no)
   (distinct ~(((cat clause)
                (mood yes-no)
                (tense present)
                (deontic-modality "has to")
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept r)))))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (mood yes-no)
                (tense present)
                (deontic-modality "has to")
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter")))
                         (affected ((cat common) (lex "door"))))))))))

(def-test modal-ruth-doesnt-have-to-open-the-letter
  "Ruth doesn't have to open the letter."
  ((cat clause)
   (tense present)
   (deontic-modality "has to")
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-ruth-does-not-have-to-open-the-letter
  "Ruth does not have to open the letter."
  ((cat clause)
   (tense present)
   (deontic-modality "has to")
   (polarity negative)
   (formality formal)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-ruth-isnt-going-to-open-the-letter
  "Ruth isn't going to open the letter."
  ((cat clause)
   (tense present)
   (epistemic-modality "is going to")
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-she-isnt-going-to-open-the-letter
  "She isn't going to open the letter."
  ((cat clause)
   (tense present)
   (epistemic-modality "is going to")
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (gender feminine)))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-i-dont-have-to-open-the-letter
  "I don't have to open the letter."
  ((cat clause)
   (tense present)
   (deontic-modality "have to")
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (person first) (number singular)))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-im-not-going-to-open-the-letter
  "I'm not going to open the letter."
  ((cat clause)
   (tense present)
   (epistemic-modality "am going to")
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat personal-pronoun) (person first) (number singular)))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-ruth-didnt-have-to-open-the-letter
  "Ruth didn't have to open the letter."
  ((cat clause)
   (tense present)
   (deontic-modality "had to")
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-ruth-hasnt-got-to-open-the-letter
  "Ruth hasn't got to open the letter."
  ((cat clause)
   (tense present)
   (deontic-modality "has got to")
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-ruth-ought-not-to-open-the-letter
  "Ruth ought not to open the letter."
  ((cat clause)
   (tense present)
   (deontic-modality "ought to")
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-ruth-had-better-not-open-the-letter
  "Ruth had better not open the letter."
  ((cat clause)
   (tense present)
   (deontic-modality "had better")
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-ruth-would-rather-not-open-the-letter
  "Ruth would rather not open the letter."
  ((cat clause)
   (tense present)
   (epistemic-modality "would rather")
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-ruth-didnt-use-to-open-the-letter
  "Ruth didn't use to open the letter."
  ((cat clause)
   (tense present)
   (epistemic-modality "used to")
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-ruth-isnt-able-to-open-the-letter
  "Ruth isn't able to open the letter."
  ((cat clause)
   (tense present)
   (epistemic-modality "is able to")
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-ruth-doesnt-need-to-open-the-letter
  "Ruth doesn't need to open the letter."
  ((cat clause)
   (tense present)
   (deontic-modality "needs to")
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-ruth-wont-have-to-open-the-letter
  "Ruth won't have to open the letter."
  ((cat clause)
   (tense present)
   (deontic-modality "will have to")
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-ruth-must-not-open-the-letter
  "Ruth must not open the letter."
  ((cat clause)
   (tense present)
   (deontic-modality "must")
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-ruth-doesnt-have-to-have-opened-the-letter
  "Ruth doesn't have to have opened the letter."
  ((cat clause)
   (tense past)
   (deontic-modality "has to")
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-ruth-doesnt-have-to-be-opening-the-letter
  "Ruth doesn't have to be opening the letter."
  ((cat clause)
   (tense present-progressive)
   (deontic-modality "has to")
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-the-letter-isnt-going-to-be-opened-by-ruth
  "The letter isn't going to be opened by Ruth."
  ((cat clause)
   (tense present)
   (epistemic-modality "is going to")
   (focus {^ partic affected})
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-ruth-isnt-going-to-be-tired
  "Ruth isn't going to be tired."
  ((cat clause)
   (tense present)
   (epistemic-modality "is going to")
   (polarity negative)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat ap) (lex "tired")))))))

(def-test modal-there-isnt-going-to-be-a-letter
  "There isn't going to be a letter."
  ((cat clause)
   (tense present)
   (epistemic-modality "is going to")
   (polarity negative)
   (proc ((type existential)))
   (partic ((located ((cat common) (definite no) (lex "letter")))))))

(def-test modal-ruth-doesnt-always-have-to-open-the-letter
  "Ruth doesn't always have to open the letter."
  ((cat clause)
   (tense present)
   (deontic-modality "has to")
   (polarity negative)
   (adverb ((lex "always")))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-ruth-doesnt-just-have-to-open-the-letter
  "Ruth doesn't just have to open the letter."
  ((cat clause)
   (tense present)
   (deontic-modality "has to")
   (polarity negative)
   (focusing-1 ((lex "just") (on {^2 proc}) (under-negation yes)))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-ruth-just-doesnt-have-to-open-the-letter
  "Ruth just doesn't have to open the letter."
  ((cat clause)
   (tense present)
   (deontic-modality "has to")
   (polarity negative)
   (focusing-1 ((lex "just") (on {^2 proc}) (under-negation no)))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-who-doesnt-have-to-open-the-letter
  "Who doesn't have to open the letter?"
  ((cat clause)
   (mood wh)
   (scope {^ partic agent})
   (tense present)
   (deontic-modality "has to")
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-who-isnt-going-to-open-the-letter
  "Who isn't going to open the letter?"
  ((cat clause)
   (mood wh)
   (scope {^ partic agent})
   (tense present)
   (epistemic-modality "is going to")
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-who-had-better-not-open-the-letter
  "Who had better not open the letter?"
  ((cat clause)
   (mood wh)
   (scope {^ partic agent})
   (tense present)
   (deontic-modality "had better")
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-what-doesnt-ruth-have-to-open
  "What doesn't Ruth have to open?"
  ((cat clause)
   (mood wh)
   (scope {^ partic affected})
   (tense present)
   (deontic-modality "has to")
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-who-doesnt-have-to
  "Who doesn't have to?"
  ((cat clause)
   (mood wh)
   (scope {^ partic agent})
   (tense present)
   (deontic-modality "has to")
   (polarity negative)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-ruth-doesnt-have-to
  "Ruth doesn't have to."
  ((cat clause)
   (tense present)
   (deontic-modality "has to")
   (polarity negative)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-ruth-isnt-going-to
  "Ruth isn't going to."
  ((cat clause)
   (tense present)
   (epistemic-modality "is going to")
   (polarity negative)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-ruth-had-better-not
  "Ruth had better not."
  ((cat clause)
   (tense present)
   (deontic-modality "had better")
   (polarity negative)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-peter-doesnt-have-to-either
  "Peter doesn't have to either."
  ((cat clause)
   (tense present)
   (deontic-modality "has to")
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (affected ((cat common) (lex "letter")))))
   (verb-phrase-ellipsis yes)
   (focusing-1 ((lex "too") (on {^2 partic agent})))))

(def-test modal-ruth-doesnt-have-to-open-the-letter-does-she
  "Ruth doesn't have to open the letter, does she?"
  ((cat clause)
   (tense present)
   (deontic-modality "has to")
   (polarity negative)
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-ruth-isnt-going-to-open-the-letter-is-she
  "Ruth isn't going to open the letter, is she?"
  ((cat clause)
   (tense present)
   (epistemic-modality "is going to")
   (polarity negative)
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-ruth-ought-not-to-open-the-letter-should-she
  "Ruth ought not to open the letter, should she?"
  ((cat clause)
   (tense present)
   (deontic-modality "ought to")
   (polarity negative)
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-ruth-had-better-not-open-the-letter-had-she
  "Ruth had better not open the letter, had she?"
  ((cat clause)
   (tense present)
   (deontic-modality "had better")
   (polarity negative)
   (tag yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-this-letter-ruth-doesnt-have-to-open
  "This letter, Ruth doesn't have to open."
  ((cat clause)
   (tense present)
   (deontic-modality "has to")
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))))

(def-test modal-its-ruth-who-doesnt-have-to-open-the-letter
  "It's Ruth who doesn't have to open the letter."
  ((cat clause)
   (tense present)
   (deontic-modality "has to")
   (polarity negative)
   (cleft ((on {^2 partic agent})))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-peter-knows-that-ruth-doesnt-have-to-open-the-letter
  "Peter knows that Ruth doesn't have to open the letter."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense present)
                         (deontic-modality "has to")
                         (polarity negative)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (lex "letter")))))))))))

(def-test modal-peter-knows-whether-ruth-doesnt-have-to-open-the-letter
  "Peter knows whether Ruth doesn't have to open the letter."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood bound-nominal-declarative)
                         (binder ((lex "whether")))
                         (tense present)
                         (deontic-modality "has to")
                         (polarity negative)
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (lex "letter")))))))))))

(def-test modal-the-letter-that-ruth-doesnt-have-to-open
  "The letter that Ruth doesn't have to open."
  ((cat common)
   (lex "letter")
   (qualifier ((cat clause)
               (mood relative)
               (restrictive yes)
               (tense present)
               (deontic-modality "has to")
               (polarity negative)
               (scope {^ partic affected})
               (proc ((type material) (lex "open")))
               (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
                        (affected ((cat common)))))))))

(def-test modal-ruth-doesnt-have-to-open-the-letter-and-neither-does-peter
  "Ruth doesn't have to open the letter and neither does Peter."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (distinct ~(((cat clause)
                (tense present)
                (deontic-modality "has to")
                (polarity negative)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (tense present)
                (deontic-modality "has to")
                (polarity negative)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter")))
                         (affected ((cat common) (lex "letter")))))
                (verb-phrase-ellipsis yes)
                (focusing-1 ((lex "so") (on {^2 partic agent}))))))))

(def-test modal-ruth-doesnt-have-to-open-the-letter-and-doesnt-have-to-close-the-door
  "Ruth doesn't have to open the letter and doesn't have to close the door."
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (tense present)
                (deontic-modality "has to")
                (polarity negative)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept r)))))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (tense present)
                (deontic-modality "has to")
                (polarity negative)
                (proc ((type material) (lex "close")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept r)))))
                         (affected ((cat common) (lex "door"))))))))))

(def-test modal-ruth-has-to-open-the-letter-and-doesnt-have-to-close-the-door
  "Ruth has to open the letter and doesn't have to close the door."
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (tense present)
                (deontic-modality "has to")
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept r)))))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (tense present)
                (deontic-modality "has to")
                (polarity negative)
                (proc ((type material) (lex "close")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept r)))))
                         (affected ((cat common) (lex "door"))))))))))

(def-test modal-ruth-doesnt-have-to-open-the-letter-and-must-not-close-the-door
  "Ruth doesn't have to open the letter and must not close the door."
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (tense present)
                (deontic-modality "has to")
                (polarity negative)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept r)))))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (tense present)
                (deontic-modality "must")
                (polarity negative)
                (proc ((type material) (lex "close")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept r)))))
                         (affected ((cat common) (lex "door"))))))))))

(def-test modal-doesnt-ruth-have-to-open-the-letter-and-doesnt-ruth-have-to-close-the-door
  "Doesn't Ruth have to open the letter and doesn't Ruth have to close the door?"
  ((cat clause)
   (complex conjunction)
   (mood yes-no)
   (distinct ~(((cat clause)
                (mood yes-no)
                (tense present)
                (deontic-modality "has to")
                (polarity negative)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept r)))))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (mood yes-no)
                (tense present)
                (deontic-modality "has to")
                (polarity negative)
                (proc ((type material) (lex "close")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept r)))))
                         (affected ((cat common) (lex "door"))))))))))

(def-test modal-ruth-doesnt-have-to-pick-the-letter-up
  "Ruth doesn't have to pick the letter up."
  ((cat clause)
   (tense present)
   (deontic-modality "has to")
   (polarity negative)
   (proc ((type material) (lex "pick") (particle "up")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test modal-neither-had-peter
  "Neither had Peter."
  ((cat clause)
   (tense present)
   (deontic-modality "had better")
   (polarity negative)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
   (focusing-1 ((lex "so") (on {^2 partic agent})))
   (verb-phrase-ellipsis yes)))

(def-test modal-only-this-letter-is-ruth-not-going-to-open
  "Only this letter is Ruth not going to open."
  ((cat clause)
   (tense present)
   (epistemic-modality "is going to")
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (focusing-1 ((lex "only") (on {^2 partic affected})))))

(def-test modal-refused-inversion-had-better
  "<fail>"
  ((cat clause)
   (tense present)
   (deontic-modality "had better")
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))
   (topic ((on {^2 partic affected})))
   (focusing-1 ((lex "only") (on {^2 partic affected})))))

(def-test modal-ruth-may-not-have-to-open-the-letter
  "Ruth may not have to open the letter."
  ((cat clause)
   (tense present)
   (epistemic-modality "may have to")
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

;; ============================================================
;; PREPOSITIONAL PASSIVES
;; ============================================================
;; The participant is a pp in both voices.  (voice passive), or focus on the phrase or its np, makes the noun phrase the
;; subject, and the preposition stays after the verb: The letter was looked at by Ruth.  See code/passive.lisp.  In "<fail>"
;; the clause has no such passive.

(def-test passive-ruth-looked-at-the-letter
  "Ruth looked at the letter."
  ((cat clause)
   (tense past)
   (proc ((type lexical)
          (lex "look")
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-the-letter-was-looked-at-by-ruth
  "The letter was looked at by Ruth."
  ((cat clause)
   (tense past)
   (proc ((type lexical)
          (lex "look")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-the-letter-was-looked-at-by-ruth-2
  "The letter was looked at by Ruth."
  ((cat clause)
   (tense past)
   (focus {^ lex-roles target})
   (proc ((type lexical)
          (lex "look")
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-the-letter-was-looked-at-by-ruth-3
  "The letter was looked at by Ruth."
  ((cat clause)
   (tense past)
   (focus {^ lex-roles target np})
   (proc ((type lexical)
          (lex "look")
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-the-letter-was-looked-at
  "The letter was looked at."
  ((cat clause)
   (tense past)
   (agentless yes)
   (proc ((type lexical)
          (lex "look")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-ruth-looked-at-the-letter-2
  "Ruth looked at the letter."
  ((cat clause)
   (tense past)
   (focus {^ lex-roles looker})
   (proc ((type lexical)
          (lex "look")
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-what-did-ruth-look-at
  "What did Ruth look at?"
  ((cat clause)
   (mood wh)
   (scope {^ lex-roles target np})
   (tense past)
   (proc ((type lexical)
          (lex "look")
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-what-was-looked-at-by-ruth
  "What was looked at by Ruth?"
  ((cat clause)
   (mood wh)
   (scope {^ lex-roles target})
   (tense past)
   (proc ((type lexical)
          (lex "look")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-what-was-looked-at-by-ruth-2
  "What was looked at by Ruth?"
  ((cat clause)
   (mood wh)
   (scope {^ lex-roles target np})
   (tense past)
   (proc ((type lexical)
          (lex "look")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-who-was-looked-at-by-ruth
  "Who was looked at by Ruth?"
  ((cat clause)
   (mood wh)
   (scope {^ lex-roles target})
   (tense past)
   (proc ((type lexical)
          (lex "look")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp)
                        (prep ((lex "at")))
                        (np ((cat proper) (animate yes) (gender masculine) (lex "Sam")))))))))

(def-test passive-was-the-letter-looked-at-by-ruth
  "Was the letter looked at by Ruth?"
  ((cat clause)
   (mood yes-no)
   (tense past)
   (proc ((type lexical)
          (lex "look")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-by-whom-was-the-letter-looked-at
  "By whom was the letter looked at?"
  ((cat clause)
   (mood wh)
   (scope {^ lex-roles looker})
   (tense past)
   (proc ((type lexical)
          (lex "look")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-sam-was-talked-to-about-the-letter-by-ruth
  "Sam was talked to about the letter by Ruth."
  ((cat clause)
   (tense past)
   (proc ((type lexical)
          (lex "talk")
          (voice passive)
          (subcat ((1 {^3 lex-roles a}) (2 {^3 lex-roles b}) (3 {^3 lex-roles c})))))
   (lex-roles ((a ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (b ((cat pp)
                   (prep ((lex "to")))
                   (np ((cat proper) (animate yes) (gender masculine) (lex "Sam")))))
               (c ((cat pp) (prep ((lex "about"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-care-was-taken-of-the-letter-by-ruth
  "Care was taken of the letter by Ruth."
  ((cat clause)
   (tense past)
   (proc ((type lexical)
          (lex "take")
          (voice passive)
          (subcat ((1 {^3 lex-roles a}) (2 {^3 lex-roles b}) (3 {^3 lex-roles c})))))
   (lex-roles ((a ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (b ((cat common) (determiner none) (lex "care")))
               (c ((cat pp) (prep ((lex "of"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-the-letter-was-taken-care-of-by-ruth
  "The letter was taken care of by Ruth."
  ((cat clause)
   (tense past)
   (focus {^ lex-roles c})
   (proc ((type lexical)
          (lex "take")
          (subcat ((1 {^3 lex-roles a}) (2 {^3 lex-roles b}) (3 {^3 lex-roles c})))))
   (lex-roles ((a ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (b ((cat common) (determiner none) (lex "care")))
               (c ((cat pp) (prep ((lex "of"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-the-letter-was-taken-care-of-by-ruth-2
  "The letter was taken care of by Ruth."
  ((cat clause)
   (tense past)
   (focus {^ lex-roles c np})
   (proc ((type lexical)
          (lex "take")
          (voice passive)
          (subcat ((1 {^3 lex-roles a}) (2 {^3 lex-roles b}) (3 {^3 lex-roles c})))))
   (lex-roles ((a ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (b ((cat common) (determiner none) (lex "care")))
               (c ((cat pp) (prep ((lex "of"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-sam-was-asked-about-the-letter-by-ruth
  "Sam was asked about the letter by Ruth."
  ((cat clause)
   (tense past)
   (proc ((type lexical)
          (lex "ask")
          (voice passive)
          (subcat ((1 {^3 lex-roles a}) (2 {^3 lex-roles b}) (3 {^3 lex-roles c})))))
   (lex-roles ((a ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (b ((cat proper) (animate yes) (gender masculine) (lex "Sam")))
               (c ((cat pp) (prep ((lex "about"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-the-letter-was-put-up-with-by-ruth
  "The letter was put up with by Ruth."
  ((cat clause)
   (tense past)
   (proc ((type lexical)
          (lex "put")
          (particle "up")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "with"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-ruth-put-up-with-the-letter
  "Ruth put up with the letter."
  ((cat clause)
   (tense past)
   (proc ((type lexical)
          (lex "put")
          (particle "up")
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "with"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-ruth-put-up-with-it
  "Ruth put up with it."
  ((cat clause)
   (tense past)
   (proc ((type lexical)
          (lex "put")
          (particle "up")
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "with"))) (np ((cat personal-pronoun)))))))))

(def-test passive-this-bed-was-slept-in-by-ruth
  "This bed was slept in by Ruth."
  ((cat clause)
   (tense past)
   (focus {^ circum location})
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((location ((cat pp)
                       (prep ((lex "in")))
                       (np ((cat common) (distance near) (lex "bed")))))))))

(def-test passive-this-bed-was-slept-in-by-ruth-2
  "This bed was slept in by Ruth."
  ((cat clause)
   (tense past)
   (focus {^ circum location np})
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((location ((cat pp)
                       (prep ((lex "in")))
                       (np ((cat common) (distance near) (lex "bed")))))))))

(def-test passive-this-bed-was-slept-in-by-ruth-3
  "This bed was slept in by Ruth."
  ((cat clause)
   (tense past)
   (focus {^ pred-modif location})
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (pred-modif ((location ((cat pp)
                           (prep ((lex "in")))
                           (np ((cat common) (distance near) (lex "bed")))))))))

(def-test passive-what-was-slept-in-by-ruth
  "What was slept in by Ruth?"
  ((cat clause)
   (tense past)
   (focus {^ circum location})
   (mood wh)
   (scope {^ circum location})
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((location ((cat pp)
                       (prep ((lex "in")))
                       (np ((cat common) (distance near) (lex "bed")))))))))

(def-test passive-refused-
  "<fail>"
  ((cat clause)
   (tense past)
   (focus {^ circum location})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (circum ((location ((cat pp)
                       (prep ((lex "in")))
                       (np ((cat common) (distance near) (lex "bed")))))))))

(def-test passive-ruth-thought-of-the-letter
  "Ruth thought of the letter."
  ((cat clause)
   (tense past)
   (proc ((type mental) (lex "think")))
   (partic ((processor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (phenomenon ((cat pp) (prep ((lex "of"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-the-letter-was-thought-of-by-ruth
  "The letter was thought of by Ruth."
  ((cat clause)
   (tense past)
   (proc ((type mental) (lex "think") (voice passive)))
   (partic ((processor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (phenomenon ((cat pp) (prep ((lex "of"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-the-letter-was-thought-of-by-ruth-2
  "The letter was thought of by Ruth."
  ((cat clause)
   (tense past)
   (focus {^ partic phenomenon})
   (proc ((type mental) (lex "think")))
   (partic ((processor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (phenomenon ((cat pp) (prep ((lex "of"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-ruth-spoke-to-sam
  "Ruth spoke to Sam."
  ((cat clause)
   (tense past)
   (proc ((type verbal) (lex "speak")))
   (partic ((sayer ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (addressee ((cat pp)
                        (prep ((lex "to")))
                        (np ((cat proper) (animate yes) (gender masculine) (lex "Sam")))))))))

(def-test passive-sam-was-spoken-to-by-ruth
  "Sam was spoken to by Ruth."
  ((cat clause)
   (tense past)
   (proc ((type verbal) (lex "speak") (voice passive)))
   (partic ((sayer ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (addressee ((cat pp)
                        (prep ((lex "to")))
                        (np ((cat proper) (animate yes) (gender masculine) (lex "Sam")))))))))

(def-test passive-who-was-spoken-to-by-ruth
  "Who was spoken to by Ruth?"
  ((cat clause)
   (mood wh)
   (scope {^ partic addressee})
   (tense past)
   (proc ((type verbal) (lex "speak") (voice passive)))
   (partic ((sayer ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (addressee ((cat pp)
                        (prep ((lex "to")))
                        (np ((cat proper) (animate yes) (gender masculine) (lex "Sam")))))))))

(def-test passive-to-whom-did-ruth-speak
  "To whom did Ruth speak?"
  ((cat clause)
   (mood wh)
   (scope {^ partic addressee})
   (tense past)
   (proc ((type verbal) (lex "speak")))
   (partic ((sayer ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (addressee ((cat pp)
                        (prep ((lex "to")))
                        (np ((cat proper) (animate yes) (gender masculine) (lex "Sam")))))))))

(def-test passive-ruth-lived-in-this-bed
  "Ruth lived in this bed."
  ((cat clause)
   (tense past)
   (proc ((type locative) (lex "live")))
   (partic ((located ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (location ((cat pp)
                       (prep ((lex "in")))
                       (np ((cat common) (distance near) (lex "bed")))))))))

(def-test passive-this-bed-was-lived-in-by-ruth
  "This bed was lived in by Ruth."
  ((cat clause)
   (tense past)
   (proc ((type locative) (lex "live") (voice passive)))
   (partic ((located ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (location ((cat pp)
                       (prep ((lex "in")))
                       (np ((cat common) (distance near) (lex "bed")))))))))

(def-test passive-this-bed-was-lived-in-by-ruth-2
  "This bed was lived in by Ruth."
  ((cat clause)
   (tense past)
   (focus {^ partic location})
   (proc ((type locative) (lex "live")))
   (partic ((located ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (location ((cat pp)
                       (prep ((lex "in")))
                       (np ((cat common) (distance near) (lex "bed")))))))))

(def-test passive-what-was-lived-in-by-ruth
  "What was lived in by Ruth?"
  ((cat clause)
   (mood wh)
   (scope {^ partic location})
   (tense past)
   (proc ((type locative) (lex "live") (voice passive)))
   (partic ((located ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (location ((cat pp)
                       (prep ((lex "in")))
                       (np ((cat common) (distance near) (lex "bed")))))))))

(def-test passive-where-did-ruth-live
  "Where did Ruth live?"
  ((cat clause)
   (mood wh)
   (scope {^ partic location})
   (tense past)
   (proc ((type locative) (lex "live")))
   (partic ((located ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (location ((cat pp)
                       (prep ((lex "in")))
                       (np ((cat common) (distance near) (lex "bed")))))))))

(def-test passive-refused-2
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep") (voice passive)))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test passive-the-letter-was-looked-at-carefully-by-ruth
  "The letter was looked at carefully by Ruth."
  ((cat clause)
   (tense past)
   (post-adverb ((lex "carefully")))
   (proc ((type lexical)
          (lex "look")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-the-letter-was-carefully-looked-at-by-ruth
  "The letter was carefully looked at by Ruth."
  ((cat clause)
   (tense past)
   (internal-adverb ((lex "carefully")))
   (proc ((type lexical)
          (lex "look")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-the-letter-that-was-looked-at-by-ruth-was-open
  "The letter that was looked at by Ruth was open."
  ((cat clause)
   (tense past)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common)
                      (lex "letter")
                      (qualifier ((cat clause)
                                  (mood relative)
                                  (restrictive yes)
                                  (scope {^ lex-roles target})
                                  (tense past)
                                  (proc ((type lexical)
                                         (lex "look")
                                         (voice passive)
                                         (subcat ((1 {^3 lex-roles looker})
                                                  (2 {^3 lex-roles target})))))
                                  (lex-roles ((looker ((cat proper)
                                                       (animate yes)
                                                       (gender feminine)
                                                       (lex "Ruth")))
                                              (target ((cat pp)
                                                       (prep ((lex "at")))
                                                       (np ((cat common)))))))))))
            (attribute ((cat ap) (lex "open")))))))

(def-test passive-the-letter-that-was-looked-at-by-ruth-was-open-2
  "The letter that was looked at by Ruth was open."
  ((cat clause)
   (tense past)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common)
                      (lex "letter")
                      (qualifier ((cat clause)
                                  (mood relative)
                                  (restrictive yes)
                                  (scope {^ lex-roles target np})
                                  (tense past)
                                  (proc ((type lexical)
                                         (lex "look")
                                         (voice passive)
                                         (subcat ((1 {^3 lex-roles looker})
                                                  (2 {^3 lex-roles target})))))
                                  (lex-roles ((looker ((cat proper)
                                                       (animate yes)
                                                       (gender feminine)
                                                       (lex "Ruth")))
                                              (target ((cat pp)
                                                       (prep ((lex "at")))
                                                       (np ((cat common)))))))))))
            (attribute ((cat ap) (lex "open")))))))

(def-test passive-the-letter-that-was-looked-at-was-open
  "The letter that was looked at was open."
  ((cat clause)
   (tense past)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common)
                      (lex "letter")
                      (qualifier ((cat clause)
                                  (mood relative)
                                  (restrictive yes)
                                  (scope {^ lex-roles target})
                                  (tense past)
                                  (agentless yes)
                                  (proc ((type lexical)
                                         (lex "look")
                                         (voice passive)
                                         (subcat ((1 {^3 lex-roles looker})
                                                  (2 {^3 lex-roles target})))))
                                  (lex-roles ((looker ((cat proper)
                                                       (animate yes)
                                                       (gender feminine)
                                                       (lex "Ruth")))
                                              (target ((cat pp)
                                                       (prep ((lex "at")))
                                                       (np ((cat common)))))))))))
            (attribute ((cat ap) (lex "open")))))))

(def-test passive-the-bed-that-was-slept-in-by-ruth-was-open
  "The bed that was slept in by Ruth was open."
  ((cat clause)
   (tense past)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common)
                      (lex "bed")
                      (qualifier ((cat clause)
                                  (mood relative)
                                  (restrictive yes)
                                  (scope {^ circum location})
                                  (tense past)
                                  (focus {^ circum location})
                                  (proc ((type material) (effective no) (lex "sleep")))
                                  (partic ((agent ((cat proper)
                                                   (animate yes)
                                                   (gender feminine)
                                                   (lex "Ruth")))))
                                  (circum ((location ((cat pp)
                                                      (prep ((lex "in")))
                                                      (np ((cat common)))))))))))
            (attribute ((cat ap) (lex "open")))))))

(def-test passive-it-was-the-letter-that-was-looked-at-by-ruth
  "It was the letter that was looked at by Ruth."
  ((cat clause)
   (tense past)
   (cleft ((on {^2 lex-roles target})))
   (proc ((type lexical)
          (lex "look")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-it-was-the-letter-that-was-looked-at-by-ruth-2
  "It was the letter that was looked at by Ruth."
  ((cat clause)
   (tense past)
   (cleft ((on {^2 lex-roles target np})))
   (proc ((type lexical)
          (lex "look")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-it-was-sam-who-was-looked-at-by-ruth
  "It was Sam who was looked at by Ruth."
  ((cat clause)
   (tense past)
   (cleft ((on {^2 lex-roles target})))
   (proc ((type lexical)
          (lex "look")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp)
                        (prep ((lex "at")))
                        (np ((cat proper) (animate yes) (gender masculine) (lex "Sam")))))))))

(def-test passive-it-was-by-ruth-that-the-letter-was-looked-at
  "It was by Ruth that the letter was looked at."
  ((cat clause)
   (tense past)
   (cleft ((on {^2 lex-roles looker})))
   (proc ((type lexical)
          (lex "look")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-it-was-this-bed-that-was-slept-in-by-ruth
  "It was this bed that was slept in by Ruth."
  ((cat clause)
   (tense past)
   (focus {^ circum location})
   (cleft ((on {^2 circum location})))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((location ((cat pp)
                       (prep ((lex "in")))
                       (np ((cat common) (distance near) (lex "bed")))))))))

(def-test passive-what-was-looked-at-by-ruth-was-the-letter
  "What was looked at by Ruth was the letter."
  ((cat clause)
   (tense past)
   (cleft ((type wh) (on {^2 lex-roles target})))
   (proc ((type lexical)
          (lex "look")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-by-ruth-the-letter-was-looked-at
  "By Ruth, the letter was looked at."
  ((cat clause)
   (tense past)
   (topic ((on {^2 lex-roles looker})))
   (proc ((type lexical)
          (lex "look")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-refused-3
  "<fail>"
  ((cat clause)
   (tense past)
   (topic ((on {^2 lex-roles target})))
   (proc ((type lexical)
          (lex "look")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-only-the-letter-was-looked-at-by-ruth
  "Only the letter was looked at by Ruth."
  ((cat clause)
   (tense past)
   (focusing-1 ((lex "only") (on {^2 lex-roles target})))
   (proc ((type lexical)
          (lex "look")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-even-the-letter-was-looked-at-by-ruth
  "Even the letter was looked at by Ruth."
  ((cat clause)
   (tense past)
   (focusing-1 ((lex "even") (on {^2 lex-roles target np})))
   (proc ((type lexical)
          (lex "look")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-the-letter-was-only-looked-at-by-ruth
  "The letter was only looked at by Ruth."
  ((cat clause)
   (tense past)
   (focusing-1 ((lex "only") (on {^2 lex-roles looker})))
   (proc ((type lexical)
          (lex "look")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-the-letter-was-looked-at-by-ruth-wasnt-it
  "The letter was looked at by Ruth, wasn't it?"
  ((cat clause)
   (tense past)
   (tag yes)
   (proc ((type lexical)
          (lex "look")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-the-letter-wasnt-looked-at-by-ruth
  "The letter wasn't looked at by Ruth."
  ((cat clause)
   (tense past)
   (polarity negative)
   (proc ((type lexical)
          (lex "look")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-sam-wants-to-be-looked-at
  "Sam wants to be looked at."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "want")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Sam")))
            (phenomenon ((cat clause)
                         (mood infinitive)
                         (controlled {^ lex-roles target})
                         (agentless yes)
                         (proc ((type lexical)
                                (lex "look")
                                (subcat ((1 {^3 lex-roles looker})
                                         (2 {^3 lex-roles target})))))
                         (lex-roles ((looker ((cat proper)
                                              (animate yes)
                                              (gender feminine)
                                              (lex "Ruth")))
                                     (target ((cat pp)
                                              (prep ((lex "at")))
                                              (np ((cat common)))))))))))))

(def-test passive-sam-wants-to-be-looked-at-2
  "Sam wants to be looked at."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "want")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Sam")))
            (phenomenon ((cat clause)
                         (mood infinitive)
                         (controlled {^ lex-roles target np})
                         (agentless yes)
                         (proc ((type lexical)
                                (lex "look")
                                (subcat ((1 {^3 lex-roles looker})
                                         (2 {^3 lex-roles target})))))
                         (lex-roles ((looker ((cat proper)
                                              (animate yes)
                                              (gender feminine)
                                              (lex "Ruth")))
                                     (target ((cat pp)
                                              (prep ((lex "at")))
                                              (np ((cat common)))))))))))))

(def-test passive-sam-was-talked-to-by-ruth-and-peter
  "Sam was talked to by Ruth and Peter."
  ((cat clause)
   (tense past)
   (proc ((type lexical)
          (lex "talk")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat np)
                        (complex conjunction)
                        (distinct ~(((cat proper)
                                     (animate yes)
                                     (gender feminine)
                                     (lex "Ruth"))
                                    ((cat proper)
                                     (animate yes)
                                     (gender masculine)
                                     (lex "Peter"))))))
               (target ((cat pp)
                        (prep ((lex "to")))
                        (np ((cat proper) (animate yes) (gender masculine) (lex "Sam")))))))))

(def-test passive-sam-and-peter-were-talked-to-by-ruth
  "Sam and Peter were talked to by Ruth."
  ((cat clause)
   (tense past)
   (proc ((type lexical)
          (lex "talk")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp)
                        (prep ((lex "to")))
                        (np ((cat np)
                             (complex conjunction)
                             (distinct ~(((cat proper)
                                          (animate yes)
                                          (gender masculine)
                                          (lex "Sam"))
                                         ((cat proper)
                                          (animate yes)
                                          (gender masculine)
                                          (lex "Peter"))))))))))))

(def-test passive-the-letters-were-looked-at-by-ruth
  "The letters were looked at by Ruth."
  ((cat clause)
   (tense past)
   (proc ((type lexical)
          (lex "look")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp)
                        (prep ((lex "at")))
                        (np ((cat common) (number plural) (lex "letter")))))))))

(def-test passive-he-was-looked-at-by-her
  "He was looked at by her."
  ((cat clause)
   (tense past)
   (proc ((type lexical)
          (lex "look")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat personal-pronoun) (animate yes) (gender feminine)))
               (target ((cat pp)
                        (prep ((lex "at")))
                        (np ((cat personal-pronoun) (animate yes) (gender masculine)))))))))

(def-test passive-the-letter-must-be-looked-at
  "The letter must be looked at."
  ((cat clause)
   (tense present)
   (deontic-modality "must")
   (agentless yes)
   (proc ((type lexical)
          (lex "look")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-the-letter-has-been-looked-at-by-ruth
  "The letter has been looked at by Ruth."
  ((cat clause)
   (tense present-perfect)
   (proc ((type lexical)
          (lex "look")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-the-letter-is-being-looked-at-by-ruth
  "The letter is being looked at by Ruth."
  ((cat clause)
   (tense present-progressive)
   (proc ((type lexical)
          (lex "look")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-does-the-letter-have-to-be-looked-at
  "Does the letter have to be looked at?"
  ((cat clause)
   (mood yes-no)
   (tense present)
   (deontic-modality "has to")
   (agentless yes)
   (proc ((type lexical)
          (lex "look")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-which-letter-was-looked-at-by-ruth
  "Which letter was looked at by Ruth?"
  ((cat clause)
   (mood wh)
   (scope {^ lex-roles target})
   (tense past)
   (proc ((type lexical)
          (lex "look")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp)
                        (prep ((lex "at")))
                        (np ((cat common) (lex "letter") (interrogative yes)))))))))

(def-test passive-which-letter-was-looked-at-by-ruth-2
  "Which letter was looked at by Ruth?"
  ((cat clause)
   (mood wh)
   (scope {^ lex-roles target np})
   (tense past)
   (proc ((type lexical)
          (lex "look")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp)
                        (prep ((lex "at")))
                        (np ((cat common) (lex "letter") (interrogative yes)))))))))

(def-test passive-whose-letter-was-looked-at-by-ruth
  "Whose letter was looked at by Ruth?"
  ((cat clause)
   (mood wh)
   (scope {^ lex-roles target})
   (tense past)
   (proc ((type lexical)
          (lex "look")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp)
                        (prep ((lex "at")))
                        (np ((cat common)
                             (lex "letter")
                             (possessor ((cat question-pronoun)))))))))))

(def-test passive-peter-knows-that-the-letter-was-looked-at-by-ruth
  "Peter knows that the letter was looked at by Ruth."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood bound-nominal)
                         (tense past)
                         (proc ((type lexical)
                                (lex "look")
                                (voice passive)
                                (subcat ((1 {^3 lex-roles looker})
                                         (2 {^3 lex-roles target})))))
                         (lex-roles ((looker ((cat proper)
                                              (animate yes)
                                              (gender feminine)
                                              (lex "Ruth")))
                                     (target ((cat pp)
                                              (prep ((lex "at")))
                                              (np ((cat common) (lex "letter")))))))))))))

(def-test passive-peter-knows-whether-the-letter-was-looked-at-by-ruth
  "Peter knows whether the letter was looked at by Ruth."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood bound-nominal-declarative)
                         (binder ((lex "whether")))
                         (tense past)
                         (proc ((type lexical)
                                (lex "look")
                                (voice passive)
                                (subcat ((1 {^3 lex-roles looker})
                                         (2 {^3 lex-roles target})))))
                         (lex-roles ((looker ((cat proper)
                                              (animate yes)
                                              (gender feminine)
                                              (lex "Ruth")))
                                     (target ((cat pp)
                                              (prep ((lex "at")))
                                              (np ((cat common) (lex "letter")))))))))))))

(def-test passive-peter-knows-what-was-looked-at-by-ruth
  "Peter knows what was looked at by Ruth."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood wh-nominal)
                         (scope {^ lex-roles target})
                         (tense past)
                         (proc ((type lexical)
                                (lex "look")
                                (voice passive)
                                (subcat ((1 {^3 lex-roles looker})
                                         (2 {^3 lex-roles target})))))
                         (lex-roles ((looker ((cat proper)
                                              (animate yes)
                                              (gender feminine)
                                              (lex "Ruth")))
                                     (target ((cat pp)
                                              (prep ((lex "at")))
                                              (np ((cat common) (lex "letter")))))))))))))

(def-test passive-what-does-peter-know-was-looked-at-by-ruth
  "What does Peter know was looked at by Ruth?"
  ((cat clause)
   (tense present)
   (mood wh)
   (scope {^ partic phenomenon lex-roles target})
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood bound-nominal-declarative)
                         (binder ((lex "")))
                         (tense past)
                         (proc ((type lexical)
                                (lex "look")
                                (voice passive)
                                (subcat ((1 {^3 lex-roles looker})
                                         (2 {^3 lex-roles target})))))
                         (lex-roles ((looker ((cat proper)
                                              (animate yes)
                                              (gender feminine)
                                              (lex "Ruth")))
                                     (target ((cat pp)
                                              (prep ((lex "at")))
                                              (np ((cat common) (lex "letter")))))))))))))

(def-test passive-what-does-peter-know-was-looked-at-by-ruth-2
  "What does Peter know was looked at by Ruth?"
  ((cat clause)
   (tense present)
   (mood wh)
   (scope {^ partic phenomenon lex-roles target np})
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood bound-nominal-declarative)
                         (binder ((lex "")))
                         (tense past)
                         (proc ((type lexical)
                                (lex "look")
                                (voice passive)
                                (subcat ((1 {^3 lex-roles looker})
                                         (2 {^3 lex-roles target})))))
                         (lex-roles ((looker ((cat proper)
                                              (animate yes)
                                              (gender feminine)
                                              (lex "Ruth")))
                                     (target ((cat pp)
                                              (prep ((lex "at")))
                                              (np ((cat common) (lex "letter")))))))))))))

(def-test passive-refused-4
  "<fail>"
  ((cat clause)
   (tense present)
   (cleft ((on {^2 partic phenomenon lex-roles target})))
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood bound-nominal-declarative)
                         (binder ((lex "")))
                         (tense past)
                         (proc ((type lexical)
                                (lex "look")
                                (voice passive)
                                (subcat ((1 {^3 lex-roles looker})
                                         (2 {^3 lex-roles target})))))
                         (lex-roles ((looker ((cat proper)
                                              (animate yes)
                                              (gender feminine)
                                              (lex "Ruth")))
                                     (target ((cat pp)
                                              (prep ((lex "at")))
                                              (np ((cat common) (lex "letter")))))))))))))

(def-test passive-the-letter-was-looked-at-2
  "The letter was looked at."
  ((cat clause)
   (tense past)
   (focus {^ lex-roles target})
   (agentless yes)
   (proc ((type lexical)
          (lex "look")
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-the-letter-was-looked-at-by-ruth-on-monday
  "The letter was looked at by Ruth on Monday."
  ((cat clause)
   (tense past)
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat basic-proper) (lex "Monday")))))))
   (proc ((type lexical)
          (lex "look")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-on-monday-the-letter-was-looked-at-by-ruth
  "On Monday, the letter was looked at by Ruth."
  ((cat clause)
   (tense past)
   (circum ((time ((cat pp)
                   (prep ((lex "on")))
                   (np ((cat basic-proper) (lex "Monday")))
                   (position front)))))
   (proc ((type lexical)
          (lex "look")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-sleeping-was-thought-about-by-ruth
  "Sleeping was thought about by Ruth."
  ((cat clause)
   (tense past)
   (proc ((type lexical)
          (lex "think")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp)
                        (prep ((lex "about")))
                        (np ((cat clause)
                             (mood present-participle)
                             (controlled {^ partic agent})
                             (proc ((type material) (effective no) (lex "sleep")))
                             (partic ((agent ((cat proper)
                                              (animate yes)
                                              (gender feminine)
                                              (lex "Ruth")))))))))))))

(def-test passive-ruth-was-thought-about
  "Ruth was thought about."
  ((cat clause)
   (tense past)
   (agentless yes)
   (proc ((type lexical)
          (lex "think")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp)
                        (prep ((lex "about")))
                        (np ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))))

(def-test passive-the-letter-looked-at-by-ruth-was-open
  "The letter looked at by Ruth was open."
  ((cat clause)
   (tense past)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common)
                      (lex "letter")
                      (qualifier ((cat clause)
                                  (mood past-participle)
                                  (controlled {^ lex-roles target np})
                                  (proc ((type lexical)
                                         (lex "look")
                                         (voice passive)
                                         (subcat ((1 {^3 lex-roles looker})
                                                  (2 {^3 lex-roles target})))))
                                  (lex-roles ((looker ((cat proper)
                                                       (animate yes)
                                                       (gender feminine)
                                                       (lex "Ruth")))
                                              (target ((cat pp)
                                                       (prep ((lex "at")))
                                                       (np ((cat common)))))))))))
            (attribute ((cat ap) (lex "open")))))))

(def-test passive-the-letter-looked-at-by-ruth-was-open-2
  "The letter looked at by Ruth was open."
  ((cat clause)
   (tense past)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common)
                      (lex "letter")
                      (qualifier ((cat clause)
                                  (mood past-participle)
                                  (controlled {^ lex-roles target})
                                  (proc ((type lexical)
                                         (lex "look")
                                         (voice passive)
                                         (subcat ((1 {^3 lex-roles looker})
                                                  (2 {^3 lex-roles target})))))
                                  (lex-roles ((looker ((cat proper)
                                                       (animate yes)
                                                       (gender feminine)
                                                       (lex "Ruth")))
                                              (target ((cat pp)
                                                       (prep ((lex "at")))
                                                       (np ((cat common)))))))))))
            (attribute ((cat ap) (lex "open")))))))

(def-test passive-the-letter-was-looked-at-by-ruth-and-the-door-by-peter
  "The letter was looked at by Ruth and the door by Peter."
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type lexical)
                       (lex "look")
                       (voice passive)
                       (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
                (lex-roles ((looker ((cat proper)
                                     (animate yes)
                                     (gender feminine)
                                     (lex "Ruth")))
                            (target ((cat pp)
                                     (prep ((lex "at")))
                                     (np ((cat common) (lex "letter"))))))))
               ((cat clause)
                (tense past)
                (proc ((type lexical)
                       (lex "look")
                       (voice passive)
                       (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
                (lex-roles ((looker ((cat proper)
                                     (animate yes)
                                     (gender masculine)
                                     (lex "Peter")))
                            (target ((cat pp)
                                     (prep ((lex "at")))
                                     (np ((cat common) (lex "door"))))))))))))

(def-test passive-the-letter-was-looked-at-by-ruth-and-the-door-was-looked-for-by-peter
  "The letter was looked at by Ruth and the door was looked for by Peter."
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type lexical)
                       (lex "look")
                       (voice passive)
                       (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
                (lex-roles ((looker ((cat proper)
                                     (animate yes)
                                     (gender feminine)
                                     (lex "Ruth")))
                            (target ((cat pp)
                                     (prep ((lex "at")))
                                     (np ((cat common) (lex "letter"))))))))
               ((cat clause)
                (tense past)
                (proc ((type lexical)
                       (lex "look")
                       (voice passive)
                       (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
                (lex-roles ((looker ((cat proper)
                                     (animate yes)
                                     (gender masculine)
                                     (lex "Peter")))
                            (target ((cat pp)
                                     (prep ((lex "for")))
                                     (np ((cat common) (lex "door"))))))))))))

(def-test passive-the-letter-was-looked-at-and-was-thought-about
  "The letter was looked at and was thought about."
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (tense past)
                (agentless yes)
                (proc ((type lexical)
                       (lex "look")
                       (voice passive)
                       (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
                (lex-roles ((looker ((cat proper)
                                     (animate yes)
                                     (gender feminine)
                                     (lex "Ruth")))
                            (target ((cat pp)
                                     (prep ((lex "at")))
                                     (np ((cat common)
                                          (lex "letter")
                                          (index ((concept l))))))))))
               ((cat clause)
                (tense past)
                (agentless yes)
                (proc ((type lexical)
                       (lex "think")
                       (voice passive)
                       (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
                (lex-roles ((looker ((cat proper)
                                     (animate yes)
                                     (gender feminine)
                                     (lex "Ruth")))
                            (target ((cat pp)
                                     (prep ((lex "about")))
                                     (np ((cat common)
                                          (lex "letter")
                                          (index ((concept l))))))))))))))

(def-test passive-the-letter-was
  "The letter was."
  ((cat clause)
   (tense past)
   (verb-phrase-ellipsis yes)
   (proc ((type lexical)
          (lex "look")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-the-letter-was-looked-at-by-ruth-and-the-door-was-too
  "The letter was looked at by Ruth and the door was too."
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type lexical)
                       (lex "look")
                       (voice passive)
                       (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
                (lex-roles ((looker ((cat proper)
                                     (animate yes)
                                     (gender feminine)
                                     (lex "Ruth")))
                            (target ((cat pp)
                                     (prep ((lex "at")))
                                     (np ((cat common) (lex "letter"))))))))
               ((cat clause)
                (tense past)
                (verb-phrase-ellipsis yes)
                (focusing-1 ((lex "too") (on {^2 lex-roles target})))
                (proc ((type lexical)
                       (lex "look")
                       (voice passive)
                       (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
                (lex-roles ((looker ((cat proper)
                                     (animate yes)
                                     (gender feminine)
                                     (lex "Ruth")))
                            (target ((cat pp)
                                     (prep ((lex "at")))
                                     (np ((cat common) (lex "door"))))))))))))

(def-test passive-so-was-the-letter
  "So was the letter."
  ((cat clause)
   (tense past)
   (verb-phrase-ellipsis yes)
   (focusing-1 ((lex "so") (on {^2 lex-roles target})))
   (proc ((type lexical)
          (lex "look")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-the-letter-was-looked-at-too
  "The letter was looked at too."
  ((cat clause)
   (tense past)
   (agentless yes)
   (focusing-1 ((lex "too") (on {^2 lex-roles target})))
   (proc ((type lexical)
          (lex "look")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-sam-was-talked-to-about-the-letter-by-ruth-2
  "Sam was talked to about the letter by Ruth."
  ((cat clause)
   (tense past)
   (focus {^ lex-roles b})
   (proc ((type lexical)
          (lex "talk")
          (subcat ((1 {^3 lex-roles a}) (2 {^3 lex-roles b}) (3 {^3 lex-roles c})))))
   (lex-roles ((a ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (b ((cat pp)
                   (prep ((lex "to")))
                   (np ((cat proper) (animate yes) (gender masculine) (lex "Sam")))))
               (c ((cat pp) (prep ((lex "about"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-refused-5
  "<fail>"
  ((cat clause)
   (tense past)
   (focus {^ lex-roles c})
   (proc ((type lexical)
          (lex "talk")
          (subcat ((1 {^3 lex-roles a}) (2 {^3 lex-roles b}) (3 {^3 lex-roles c})))))
   (lex-roles ((a ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (b ((cat pp)
                   (prep ((lex "to")))
                   (np ((cat proper) (animate yes) (gender masculine) (lex "Sam")))))
               (c ((cat pp) (prep ((lex "about"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-what-was-taken-care-of-by-ruth
  "What was taken care of by Ruth?"
  ((cat clause)
   (tense past)
   (focus {^ lex-roles c})
   (mood wh)
   (scope {^ lex-roles c})
   (proc ((type lexical)
          (lex "take")
          (subcat ((1 {^3 lex-roles a}) (2 {^3 lex-roles b}) (3 {^3 lex-roles c})))))
   (lex-roles ((a ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (b ((cat common) (determiner none) (lex "care")))
               (c ((cat pp) (prep ((lex "of"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-the-letter-was-looked-out-for-by-ruth
  "The letter was looked out for by Ruth."
  ((cat clause)
   (tense past)
   (proc ((type lexical)
          (lex "look")
          (particle "out")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "for"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-what-did-ruth-put-up-with
  "What did Ruth put up with?"
  ((cat clause)
   (mood wh)
   (scope {^ lex-roles target np})
   (tense past)
   (proc ((type lexical)
          (lex "put")
          (particle "up")
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "with"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-what-was-put-up-with-by-ruth
  "What was put up with by Ruth?"
  ((cat clause)
   (mood wh)
   (scope {^ lex-roles target})
   (tense past)
   (proc ((type lexical)
          (lex "put")
          (particle "up")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "with"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-ruth-put-with-the-letter-up
  "Ruth put with the letter up."
  ((cat clause)
   (tense past)
   (proc ((type lexical)
          (lex "put")
          (particle "up")
          (particle-position end)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "with"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-sam-was-taken-it-out-on-by-ruth
  "Sam was taken it out on by Ruth."
  ((cat clause)
   (tense past)
   (focus {^ lex-roles c})
   (proc ((type lexical)
          (lex "take")
          (particle "out")
          (subcat ((1 {^3 lex-roles a}) (2 {^3 lex-roles b}) (3 {^3 lex-roles c})))))
   (lex-roles ((a ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (b ((cat personal-pronoun)))
               (c ((cat pp)
                   (prep ((lex "on")))
                   (np ((cat proper) (animate yes) (gender masculine) (lex "Sam")))))))))

(def-test passive-refused-6
  "<fail>"
  ((cat clause)
   (tense past)
   (focus {^ lex-roles target})
   (proc ((type lexical)
          (lex "look")
          (voice active)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-refused-7
  "<fail>"
  ((cat clause)
   (tense past)
   (focus {^ lex-roles target np})
   (proc ((type lexical)
          (lex "look")
          (voice active)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter")))))))))

(def-test passive-refused-8
  "<fail>"
  ((cat clause)
   (tense past)
   (focus {^ circum location np})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (circum ((location ((cat pp)
                       (prep ((lex "in")))
                       (np ((cat common) (distance near) (lex "bed")))))))))

(def-test passive-refused-9
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep") (voice passive)))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((location ((cat pp)
                       (prep ((lex "in")))
                       (np ((cat common) (distance near) (lex "bed")))))))))

(def-test passive-refused-10
  "<fail>"
  ((cat clause)
   (tense past)
   (focus {^ circum location})
   (end-adverbial-1 {^ circum location})
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((location ((cat pp)
                       (prep ((lex "in")))
                       (np ((cat common) (distance near) (lex "bed")))))))))

(def-test passive-refused-11
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type lexical)
          (lex "look")
          (voice passive)
          (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
   (lex-roles ((looker ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
               (target ((cat pp)
                        (complex conjunction)
                        (prep ((lex "at")))
                        (np ((cat common) (lex "letter")))))))))

(def-test passive-refused-12
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type mental) (transitive no) (lex "think") (voice passive)))
   (partic ((processor ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test passive-refused-13
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type verbal) (lex "speak") (voice passive)))
   (partic ((sayer ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test passive-ruth-is-tired
  "Ruth is tired."
  ((cat clause)
   (tense present)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat ap) (lex "tired")))))))

(def-test passive-refused-14
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type lexical) (lex "sleep") (voice passive) (subcat ((1 {^3 lex-roles a})))))
   (lex-roles ((a ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test passive-where-was-the-box-pushed
  "Where was the box pushed?"
  ((cat clause)
   (tense past)
   (mood wh)
   (scope {^ partic location})
   (agentless yes)
   (proc ((type composite) (relation-type locative) (lex "push") (voice passive)))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "box")))
            (location ((cat pp)
                       (prep ((lex "to")))
                       (np ((cat common) (distance near) (lex "bed")))))))))

;; ============================================================
;; PARENTHETICALS
;; ============================================================
;; position in a relater, a role of circum, the interjection or the addressee: middle (Ruth, however, slept),
;; after-auxiliary (Ruth has, however, slept), end (Ruth slept, however).  comment is a third role of the relaters: Ruth,
;; of course, slept.  Ruth, I think, slept.  See code/parenthetical.lisp.  In "<fail>" two are in one place, or the clause
;; has no such place.

(def-test par-ruth-opened-the-letter-and-however-closed-the-door
  "Ruth opened the letter and, however, closed the door."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept r)))))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (tense past)
                (relaters ((time ((cat adv) (lex "however") (position middle)))))
                (proc ((type material) (lex "close")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept r)))))
                         (affected ((cat common) (lex "door"))))))))))

(def-test par-ruth-opened-the-letter-and-peter-however-the-door
  "Ruth opened the letter and Peter, however, the door."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept r)))))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (tense past)
                (relaters ((time ((cat adv) (lex "however") (position middle)))))
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter")
                                 (index ((concept p)))))
                         (affected ((cat common) (lex "door"))))))))))

(def-test par-ruth-has-opened-the-letter-and-peter-has-however-opened-the-door
  "Ruth has opened the letter and Peter has, however, opened the door."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (distinct ~(((cat clause)
                (tense present-perfect)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept r)))))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (tense present-perfect)
                (relaters ((time ((cat adv) (lex "however") (position after-auxiliary)))))
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter")
                                 (index ((concept p)))))
                         (affected ((cat common) (lex "door"))))))))))

(def-test par-ruth-however-opened-the-letter-and-peter-the-door
  "Ruth, however, opened the letter and Peter the door."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (distinct ~(((cat clause)
                (tense past)
                (relaters ((time ((cat adv) (lex "however") (position middle)))))
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept r)))))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter")
                                 (index ((concept p)))))
                         (affected ((cat common) (lex "door"))))))))))

(def-test par-first-ruth-opened-the-letter-and-then-closed-the-door
  "First, Ruth opened the letter and then, closed the door."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (distinct ~(((cat clause)
                (tense past)
                (relaters ((time ((cat adv) (lex "first")))))
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept r)))))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (tense past)
                (relaters ((time ((cat adv) (lex "then")))))
                (proc ((type material) (lex "close")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept r)))))
                         (affected ((cat common) (lex "door"))))))))))

(def-test par-alas-ruth-slept-and-peter-slept
  "Alas, Ruth slept and Peter slept."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (interjection ((lex "alas")))
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter"))))))))))

(def-test par-sam-ruth-slept-and-peter-slept
  "Sam, Ruth slept and Peter slept."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (addressee ((cat proper) (lex "Sam")))
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter"))))))))))

(def-test par-yes-ruth-slept-and-peter-slept
  "Yes, Ruth slept and Peter slept."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (response ((lex "yes")))
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter"))))))))))

(def-test par-ruth-slept-and-peter-slept-alas
  "Ruth slept and Peter slept, alas."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (interjection ((lex "alas") (position end)))
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter"))))))))))

(def-test par-ruth-slept-and-peter-slept-sam
  "Ruth slept and Peter slept, Sam."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (addressee ((cat proper) (lex "Sam") (position end)))
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter"))))))))))

(def-test par-refused-conj-inter
  "<fail>"
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (interjection ((lex "alas") (position middle)))
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter"))))))))))

(def-test par-refused-cleft-on-it
  "<fail>"
  ((cat clause)
   (tense past)
   (circum ((time ((cat pp)
                   (prep ((lex "on")))
                   (np ((cat proper) (lex "Monday")))
                   (position middle)))))
   (cleft ((on {^2 circum time})))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-it-was-on-monday-that-ruth-slept
  "It was on Monday that Ruth slept."
  ((cat clause)
   (tense past)
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))
   (cleft ((on {^2 circum time})))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-it-was-on-monday-however-that-ruth-slept
  "It was on Monday, however, that Ruth slept."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))
   (cleft ((on {^2 circum time})))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-refused-so-aux
  "<fail>"
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position after-auxiliary)))))
   (verb-phrase-ellipsis yes)
   (focusing-1 ((lex "so") (on {^2 partic agent})))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))))

(def-test par-on-the-table-was-however-a-letter
  "On the table was, however, a letter."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position after-auxiliary)))))
   (inversion yes)
   (front-adverbial-1 {^ circum location})
   (proc ((type material) (effective no) (lex "be")))
   (partic ((agent ((cat common) (definite no) (lex "letter")))))
   (circum ((location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))))

(def-test par-for-ruth-however-to-sleep
  "For Ruth, however, to sleep."
  ((cat clause)
   (mood for-to-infinitive)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-peter-knows-what-however-to-open
  "Peter knows what, however, to open."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood wh-infinitive)
                         (scope {^ partic affected})
                         (relaters ((time ((cat adv) (lex "however") (position middle)))))
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender masculine)
                                          (lex "Peter")))
                                  (affected ((cat common) (lex "letter")))))))))))

(def-test par-that-ruth-slept-however-surprised-peter
  "That Ruth slept, however, surprised Peter."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (proc ((type lexical)
          (lex "surprise")
          (subcat ((1 {^3 lex-roles a}) (2 {^3 lex-roles b})))))
   (lex-roles ((a ((cat clause)
                   (tense past)
                   (proc ((type material) (effective no) (lex "sleep")))
                   (partic ((agent ((cat proper)
                                    (animate yes)
                                    (gender feminine)
                                    (lex "Ruth")))))))
               (b ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))))

(def-test par-ruth-slept-peter-however-said
  "``Ruth slept,'' Peter, however, said."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (proc ((type verbal) (lex "say")))
   (partic ((sayer ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (verbalization ((cat clause)
                            (tense past)
                            (proc ((type material) (effective no) (lex "sleep")))
                            (partic ((agent ((cat proper)
                                             (animate yes)
                                             (gender feminine)
                                             (lex "Ruth")))))
                            (quoted yes)
                            (position front)))))))

(def-test par-ruth-this-time-slept
  "Ruth, this time, slept."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat common) (distance near) (lex "time") (position middle)))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-ruth-unfortunately-slept
  "Ruth, unfortunately, slept."
  ((cat clause)
   (tense past)
   (relaters ((comment ((cat adv) (lex "unfortunately")))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-ruth-gave-peter-the-letter-however
  "Ruth gave Peter the letter, however."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position end)))))
   (proc ((type composite) (relation-type possessive) (lex "give")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (possessor {^ affected})
            (possessed ((cat common) (lex "letter")))))))

(def-test par-however-ruth-slept
  "However, Ruth slept."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position front)))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-however-ruth-slept-default
  "However, Ruth slept."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however")))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-ruth-however-slept
  "Ruth, however, slept."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-ruth-slept-however
  "Ruth slept, however."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position end)))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-ruth-however-has-opened-the-letter
  "Ruth, however, has opened the letter."
  ((cat clause)
   (tense present-perfect)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-ruth-has-however-opened-the-letter
  "Ruth has, however, opened the letter."
  ((cat clause)
   (tense present-perfect)
   (relaters ((time ((cat adv) (lex "however") (position after-auxiliary)))))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-ruth-however-slept-after-auxiliary
  "Ruth, however, slept."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position after-auxiliary)))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-ruth-of-course-slept
  "Ruth, of course, slept."
  ((cat clause)
   (tense past)
   (relaters ((comment ((cat pp)
                        (prep ((lex "of")))
                        (np ((cat common) (determiner none) (lex "course")))))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-of-course-ruth-slept
  "Of course, Ruth slept."
  ((cat clause)
   (tense past)
   (relaters ((comment ((cat pp)
                        (prep ((lex "of")))
                        (np ((cat common) (determiner none) (lex "course")))
                        (position front)))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-ruth-slept-of-course
  "Ruth slept, of course."
  ((cat clause)
   (tense past)
   (relaters ((comment ((cat pp)
                        (prep ((lex "of")))
                        (np ((cat common) (determiner none) (lex "course")))
                        (position end)))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-ruth-has-in-fact-opened-the-letter
  "Ruth has, in fact, opened the letter."
  ((cat clause)
   (tense present-perfect)
   (relaters ((comment ((cat pp)
                        (prep ((lex "in")))
                        (np ((cat common) (determiner none) (lex "fact")))
                        (position after-auxiliary)))))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-ruth-of-course-slept-lex
  "Ruth, of course, slept."
  ((cat clause)
   (tense past)
   (relaters ((comment ((lex "of course")))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-ruth-then-slept
  "Ruth, then, slept."
  ((cat clause)
   (tense past)
   (relaters ((cond ((cat adv) (lex "then") (position middle)))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-ruth-slept-then
  "Ruth slept, then."
  ((cat clause)
   (tense past)
   (relaters ((cond ((cat adv) (lex "then") (position end)))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-then-ruth-slept
  "Then Ruth slept."
  ((cat clause)
   (tense past)
   (relaters ((cond ((cat adv) (lex "then")))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-ruth-i-think-slept
  "Ruth, I think, slept."
  ((cat clause)
   (tense past)
   (relaters ((comment ((cat clause)
                        (proc ((type mental) (lex "think")))
                        (partic ((processor ((cat personal-pronoun) (person first)))
                                 (phenomenon none)))))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-ruth-as-you-know-slept
  "Ruth, as you know, slept."
  ((cat clause)
   (tense past)
   (relaters ((comment ((cat clause)
                        (mood bound-adverbial)
                        (binder ((lex "as")))
                        (proc ((type mental) (lex "know")))
                        (partic ((processor ((cat personal-pronoun) (person second)))
                                 (phenomenon none)))))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-ruth-it-seems-slept
  "Ruth, it seems, slept."
  ((cat clause)
   (tense past)
   (relaters ((comment ((cat clause)
                        (tense present)
                        (proc ((type lexical)
                               (lex "seem")
                               (subcat ((1 {^3 lex-roles a})))))
                        (lex-roles ((a ((cat personal-pronoun)))))))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-ruth-peter-said-slept
  "Ruth, Peter said, slept."
  ((cat clause)
   (tense past)
   (relaters ((comment ((cat clause)
                        (tense past)
                        (proc ((type verbal) (lex "say")))
                        (partic ((sayer ((cat proper)
                                         (animate yes)
                                         (gender masculine)
                                         (lex "Peter")))
                                 (verbalization none)))))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-ruth-im-afraid-slept
  "Ruth, I'm afraid, slept."
  ((cat clause)
   (tense past)
   (relaters ((comment ((cat clause)
                        (tense present)
                        (proc ((type ascriptive)))
                        (partic ((carrier ((cat personal-pronoun) (person first)))
                                 (attribute ((cat ap) (lex "afraid")))))))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-ruth-slept-i-think
  "Ruth slept, I think."
  ((cat clause)
   (tense past)
   (relaters ((comment ((cat clause)
                        (proc ((type mental) (lex "think")))
                        (partic ((processor ((cat personal-pronoun) (person first)))
                                 (phenomenon none)))
                        (position end)))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-i-think-ruth-slept
  "I think, Ruth slept."
  ((cat clause)
   (tense past)
   (relaters ((comment ((cat clause)
                        (proc ((type mental) (lex "think")))
                        (partic ((processor ((cat personal-pronoun) (person first)))
                                 (phenomenon none)))
                        (position front)))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-did-ruth-open-the-letter-do-you-think
  "Did Ruth open the letter, do you think?"
  ((cat clause)
   (tense past)
   (mood yes-no)
   (relaters ((comment ((cat clause)
                        (mood yes-no)
                        (proc ((type mental) (lex "think")))
                        (partic ((processor ((cat personal-pronoun) (person second)))
                                 (phenomenon none)))
                        (position end)))))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-however-ruth-of-course-slept
  "However, Ruth, of course, slept."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however")))
              (comment ((cat pp)
                        (prep ((lex "of")))
                        (np ((cat common) (determiner none) (lex "course")))))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-ruth-however-slept-of-course
  "Ruth, however, slept, of course."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position middle)))
              (comment ((cat pp)
                        (prep ((lex "of")))
                        (np ((cat common) (determiner none) (lex "course")))
                        (position end)))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-ruth-of-course-has-however-opened-the-letter
  "Ruth, of course, has, however, opened the letter."
  ((cat clause)
   (tense present-perfect)
   (relaters ((time ((cat adv) (lex "however") (position after-auxiliary)))
              (comment ((cat pp)
                        (prep ((lex "of")))
                        (np ((cat common) (determiner none) (lex "course")))))))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-however-of-course-ruth-slept
  "However, of course, Ruth slept."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however")))
              (comment ((cat pp)
                        (prep ((lex "of")))
                        (np ((cat common) (determiner none) (lex "course")))
                        (position front)))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-refused-both-in-the-middle
  "<fail>"
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position middle)))
              (comment ((cat pp)
                        (prep ((lex "of")))
                        (np ((cat common) (determiner none) (lex "course")))))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-refused-both-after-subject
  "<fail>"
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position after-auxiliary)))
              (comment ((cat pp)
                        (prep ((lex "of")))
                        (np ((cat common) (determiner none) (lex "course")))))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-refused-both-end
  "<fail>"
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position end)))
              (comment ((cat pp)
                        (prep ((lex "of")))
                        (np ((cat common) (determiner none) (lex "course")))
                        (position end)))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-refused-unknown
  "<fail>"
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position top)))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-refused-unknown-comment
  "<fail>"
  ((cat clause)
   (tense past)
   (relaters ((comment ((cat pp)
                        (prep ((lex "of")))
                        (np ((cat common) (determiner none) (lex "course")))
                        (position top)))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-refused-unknown-circum
  "<fail>"
  ((cat clause)
   (tense past)
   (circum ((time ((cat pp)
                   (prep ((lex "on")))
                   (np ((cat proper) (lex "Monday")))
                   (position top)))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-ruth-is-however-tired
  "Ruth is, however, tired."
  ((cat clause)
   (relaters ((time ((cat adv) (lex "however") (position after-auxiliary)))))
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat ap) (lex "tired")))))))

(def-test par-ruth-however-is-tired
  "Ruth, however, is tired."
  ((cat clause)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat ap) (lex "tired")))))))

(def-test par-she-is-however-tired
  "She is, however, tired."
  ((cat clause)
   (relaters ((time ((cat adv) (lex "however") (position after-auxiliary)))))
   (proc ((type ascriptive)))
   (partic ((carrier ((cat personal-pronoun) (gender feminine) (animate yes)))
            (attribute ((cat ap) (lex "tired")))))))

(def-test par-she-isnt-however-tired
  "She isn't, however, tired."
  ((cat clause)
   (relaters ((time ((cat adv) (lex "however") (position after-auxiliary)))))
   (polarity negative)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat personal-pronoun) (gender feminine) (animate yes)))
            (attribute ((cat ap) (lex "tired")))))))

(def-test par-ruth-didnt-however-open-the-letter
  "Ruth didn't, however, open the letter."
  ((cat clause)
   (tense past)
   (polarity negative)
   (relaters ((time ((cat adv) (lex "however") (position after-auxiliary)))))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-ruth-however-didnt-open-the-letter
  "Ruth, however, didn't open the letter."
  ((cat clause)
   (tense past)
   (polarity negative)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-she-however-isnt-tired
  "She, however, isn't tired."
  ((cat clause)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (polarity negative)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat personal-pronoun) (gender feminine) (animate yes)))
            (attribute ((cat ap) (lex "tired")))))))

(def-test par-ruth-however-has-to-open-the-letter
  "Ruth, however, has to open the letter."
  ((cat clause)
   (tense present)
   (deontic-modality "has to")
   (relaters ((time ((cat adv) (lex "however") (position after-auxiliary)))))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-ruth-must-however-open-the-letter
  "Ruth must, however, open the letter."
  ((cat clause)
   (deontic-modality must)
   (relaters ((time ((cat adv) (lex "however") (position after-auxiliary)))))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-ruth-will-however-open-the-letter
  "Ruth will, however, open the letter."
  ((cat clause)
   (tense future)
   (relaters ((time ((cat adv) (lex "however") (position after-auxiliary)))))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-ruth-has-however-been-opening-the-letter
  "Ruth has, however, been opening the letter."
  ((cat clause)
   (tense present-perfect-progressive)
   (relaters ((time ((cat adv) (lex "however") (position after-auxiliary)))))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-ruth-was-however-opening-the-letter
  "Ruth was, however, opening the letter."
  ((cat clause)
   (tense past-progressive)
   (relaters ((time ((cat adv) (lex "however") (position after-auxiliary)))))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-ruth-however-isnt-going-to-open-the-letter
  "Ruth, however, isn't going to open the letter."
  ((cat clause)
   (tense present)
   (epistemic-modality "is going to")
   (polarity negative)
   (relaters ((time ((cat adv) (lex "however") (position after-auxiliary)))))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-ruth-did-however-open-the-letter
  "Ruth did, however, open the letter."
  ((cat clause)
   (tense past)
   (insistence yes)
   (relaters ((time ((cat adv) (lex "however") (position after-auxiliary)))))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-the-letter-was-however-opened-by-ruth
  "The letter was, however, opened by Ruth."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position after-auxiliary)))))
   (proc ((type material) (lex "open") (voice passive)))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-the-letter-however-was-opened-by-ruth
  "The letter, however, was opened by Ruth."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (proc ((type material) (lex "open") (voice passive)))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-ruth-has-however-already-opened-the-letter
  "Ruth has, however, already opened the letter."
  ((cat clause)
   (tense present-perfect)
   (relaters ((time ((cat adv) (lex "however") (position after-auxiliary)))))
   (adverb ((lex "already")))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-ruth-however-probably-has-opened-the-letter
  "Ruth, however, probably has opened the letter."
  ((cat clause)
   (tense present-perfect)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (pre-adverb ((lex "probably")))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-ruth-however-has-already-opened-the-letter
  "Ruth, however, has already opened the letter."
  ((cat clause)
   (tense present-perfect)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (adverb ((lex "already")))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-ruth-however-never-opened-the-letter
  "Ruth, however, never opened the letter."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (adverb ((lex "never")))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-ruth-however-never-opened-the-letter-aux
  "Ruth, however, never opened the letter."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position after-auxiliary)))))
   (adverb ((lex "never")))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-there-was-however-a-letter
  "There was, however, a letter."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (proc ((type existential)))
   (partic ((located ((cat common) (definite no) (lex "letter")))))))

(def-test par-there-has-however-been-a-letter
  "There has, however, been a letter."
  ((cat clause)
   (tense present-perfect)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (proc ((type existential)))
   (partic ((located ((cat common) (definite no) (lex "letter")))))))

(def-test par-was-there-however-a-letter
  "Was there, however, a letter?"
  ((cat clause)
   (tense past)
   (mood yes-no)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (proc ((type existential)))
   (partic ((located ((cat common) (definite no) (lex "letter")))))))

(def-test par-there-was-however-a-letter-aux
  "There was, however, a letter."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position after-auxiliary)))))
   (proc ((type existential)))
   (partic ((located ((cat common) (definite no) (lex "letter")))))))

(def-test par-did-ruth-however-open-the-letter
  "Did Ruth, however, open the letter?"
  ((cat clause)
   (tense past)
   (mood yes-no)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-did-ruth-however-open-the-letter-aux
  "Did Ruth, however, open the letter?"
  ((cat clause)
   (tense past)
   (mood yes-no)
   (relaters ((time ((cat adv) (lex "however") (position after-auxiliary)))))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-who-however-opened-the-letter
  "Who, however, opened the letter?"
  ((cat clause)
   (tense past)
   (mood wh)
   (scope {^ partic agent})
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-who-however-opened-the-letter-aux
  "Who, however, opened the letter?"
  ((cat clause)
   (tense past)
   (mood wh)
   (scope {^ partic agent})
   (relaters ((time ((cat adv) (lex "however") (position after-auxiliary)))))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-who-has-however-opened-the-letter
  "Who has, however, opened the letter?"
  ((cat clause)
   (tense present-perfect)
   (mood wh)
   (scope {^ partic agent})
   (relaters ((time ((cat adv) (lex "however") (position after-auxiliary)))))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-what-however-did-ruth-open
  "What, however, did Ruth open?"
  ((cat clause)
   (tense past)
   (mood wh)
   (scope {^ partic affected})
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-what-did-ruth-however-open
  "What did Ruth, however, open?"
  ((cat clause)
   (tense past)
   (mood wh)
   (scope {^ partic affected})
   (relaters ((time ((cat adv) (lex "however") (position after-auxiliary)))))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-what-of-course-did-ruth-however-open
  "What, of course, did Ruth, however, open?"
  ((cat clause)
   (tense past)
   (mood wh)
   (scope {^ partic affected})
   (relaters ((time ((cat adv) (lex "however") (position after-auxiliary)))
              (comment ((cat pp)
                        (prep ((lex "of")))
                        (np ((cat common) (determiner none) (lex "course")))))))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-however-what-did-ruth-open
  "However, what did Ruth open?"
  ((cat clause)
   (tense past)
   (mood wh)
   (scope {^ partic affected})
   (relaters ((time ((cat adv) (lex "however")))))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-what-did-ruth-open-however
  "What did Ruth open, however?"
  ((cat clause)
   (tense past)
   (mood wh)
   (scope {^ partic affected})
   (relaters ((time ((cat adv) (lex "however") (position end)))))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-is-ruth-however-tired
  "Is Ruth, however, tired?"
  ((cat clause)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (mood yes-no)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat ap) (lex "tired")))))))

(def-test par-didnt-ruth-however-open-the-letter
  "Didn't Ruth, however, open the letter?"
  ((cat clause)
   (tense past)
   (mood yes-no)
   (polarity negative)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-on-monday-however-ruth-slept
  "On Monday, however, Ruth slept."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (circum ((time ((cat pp)
                   (prep ((lex "on")))
                   (np ((cat proper) (lex "Monday")))
                   (position front)))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-on-monday-ruth-however-slept
  "On Monday, Ruth, however, slept."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position after-auxiliary)))))
   (circum ((time ((cat pp)
                   (prep ((lex "on")))
                   (np ((cat proper) (lex "Monday")))
                   (position front)))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-however-on-monday-ruth-slept
  "However, on Monday, Ruth slept."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however")))))
   (circum ((time ((cat pp)
                   (prep ((lex "on")))
                   (np ((cat proper) (lex "Monday")))
                   (position front)))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-on-monday-however-what-did-ruth-open
  "On Monday, however, what did Ruth open?"
  ((cat clause)
   (tense past)
   (mood wh)
   (scope {^ partic affected})
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (circum ((time ((cat pp)
                   (prep ((lex "on")))
                   (np ((cat proper) (lex "Monday")))
                   (position front)))))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-on-monday-however-ruth-slept-in-the-garden
  "On Monday, however, Ruth slept in the garden."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (circum ((time ((cat pp)
                   (prep ((lex "on")))
                   (np ((cat proper) (lex "Monday")))
                   (position front)))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-on-monday-however-ruth-slept-in-the-garden-order
  "On Monday, however, Ruth slept in the garden."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (circum ((location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))
            (time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-ruth-however-slept-on-monday
  "Ruth, however, slept on Monday."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-this-letter-however-ruth-opened
  "This letter, however, Ruth opened."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (topic ((on {^2 partic affected})))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))))

(def-test par-this-letter-ruth-however-opened
  "This letter, Ruth, however, opened."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position after-auxiliary)))))
   (topic ((on {^2 partic affected})))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))))

(def-test par-on-monday-however-this-letter-ruth-opened
  "On Monday, however, this letter, Ruth opened."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (topic ((on {^2 partic affected})))
   (circum ((time ((cat pp)
                   (prep ((lex "on")))
                   (np ((cat proper) (lex "Monday")))
                   (position front)))))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))))

(def-test par-however-this-letter-ruth-opened
  "However, this letter, Ruth opened."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however")))))
   (topic ((on {^2 partic affected})))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))))

(def-test par-never-however-has-ruth-opened-the-letter
  "Never, however, has Ruth opened the letter."
  ((cat clause)
   (tense present-perfect)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (front-adverbial-1 ((cat adv) (lex "never")))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-never-has-ruth-however-opened-the-letter
  "Never has Ruth, however, opened the letter."
  ((cat clause)
   (tense present-perfect)
   (relaters ((time ((cat adv) (lex "however") (position after-auxiliary)))))
   (front-adverbial-1 ((cat adv) (lex "never")))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-only-this-letter-however-did-ruth-open
  "Only this letter, however, did Ruth open."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (topic ((on {^2 partic affected})))
   (focusing-1 ((lex "only") (on {^2 partic affected})))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (distance near) (lex "letter")))))))

(def-test par-on-the-table-however-was-a-letter
  "On the table, however, was a letter."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (inversion yes)
   (front-adverbial-1 {^ circum location})
   (proc ((type material) (effective no) (lex "be")))
   (partic ((agent ((cat common) (definite no) (lex "letter")))))
   (circum ((location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))))

(def-test par-so-however-did-peter
  "So, however, did Peter."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (verb-phrase-ellipsis yes)
   (focusing-1 ((lex "so") (on {^2 partic agent})))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))))

(def-test par-it-was-ruth-however-who-opened-the-letter
  "It was Ruth, however, who opened the letter."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (cleft ((on {^2 partic agent})))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-was-it-ruth-however-who-opened-the-letter
  "Was it Ruth, however, who opened the letter?"
  ((cat clause)
   (tense past)
   (mood yes-no)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (cleft ((on {^2 partic agent})))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-what-ruth-opened-however-was-the-letter
  "What Ruth opened, however, was the letter."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (cleft ((on {^2 partic affected}) (type wh)))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-it-was-the-letter-of-course-that-ruth-has-opened
  "It was the letter, of course, that Ruth has opened."
  ((cat clause)
   (tense present-perfect)
   (relaters ((comment ((cat pp)
                        (prep ((lex "of")))
                        (np ((cat common) (determiner none) (lex "course")))))))
   (cleft ((on {^2 partic affected}) (tense past)))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-it-was-ruth-who-however-opened-the-letter
  "It was Ruth who, however, opened the letter."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position after-auxiliary)))))
   (cleft ((on {^2 partic agent})))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-it-was-ruth-who-opened-the-letter-however
  "It was Ruth who opened the letter, however."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position end)))))
   (cleft ((on {^2 partic agent})))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-what-ruth-opened-was-the-letter-however
  "What Ruth opened was the letter, however."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position end)))))
   (cleft ((on {^2 partic affected}) (type wh)))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-peter-knows-that-ruth-however-slept
  "Peter knows that Ruth, however, slept."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (relaters ((time ((cat adv) (lex "however") (position middle)))))
                         (proc ((type material) (effective no) (lex "sleep")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))))))))))

(def-test par-peter-knows-that-however-ruth-slept
  "Peter knows that, however, Ruth slept."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (relaters ((time ((cat adv) (lex "however")))))
                         (proc ((type material) (effective no) (lex "sleep")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))))))))))

(def-test par-peter-knows-that-on-monday-however-ruth-slept
  "Peter knows that on Monday, however, Ruth slept."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (relaters ((time ((cat adv) (lex "however") (position middle)))))
                         (circum ((time ((cat pp)
                                         (prep ((lex "on")))
                                         (np ((cat proper) (lex "Monday")))
                                         (position front)))))
                         (proc ((type material) (effective no) (lex "sleep")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))))))))))

(def-test par-peter-however-knows-that-ruth-slept
  "Peter, however, knows that Ruth slept."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (proc ((type material) (effective no) (lex "sleep")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))))))))
   (relaters ((time ((cat adv) (lex "however") (position middle)))))))

(def-test par-the-nurse-who-however-opened-the-letter-is-tired
  "The nurse who, however, opened the letter is tired."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common)
                      (lex "nurse")
                      (animate yes)
                      (qualifier ((cat clause)
                                  (mood relative)
                                  (restrictive yes)
                                  (scope {^ partic agent})
                                  (tense past)
                                  (relaters ((time ((cat adv)
                                                    (lex "however")
                                                    (position middle)))))
                                  (proc ((type material) (lex "open")))
                                  (partic ((agent ((cat common) (animate yes)))
                                           (affected ((cat common) (lex "letter")))))))))
            (attribute ((cat ap) (lex "tired")))))))

(def-test par-the-letter-that-ruth-however-opened-is-tired
  "The letter that Ruth, however, opened is tired."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common)
                      (lex "letter")
                      (animate no)
                      (qualifier ((cat clause)
                                  (mood relative)
                                  (restrictive yes)
                                  (scope {^ partic affected})
                                  (tense past)
                                  (relaters ((time ((cat adv)
                                                    (lex "however")
                                                    (position middle)))))
                                  (proc ((type material) (lex "open")))
                                  (partic ((agent ((cat proper)
                                                   (animate yes)
                                                   (gender feminine)
                                                   (lex "Ruth")))
                                           (affected ((cat common)))))))))
            (attribute ((cat ap) (lex "tired")))))))

(def-test par-the-letter-that-however-ruth-opened-is-tired
  "The letter that, however, Ruth opened is tired."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common)
                      (lex "letter")
                      (animate no)
                      (qualifier ((cat clause)
                                  (mood relative)
                                  (restrictive yes)
                                  (scope {^ partic affected})
                                  (tense past)
                                  (relaters ((time ((cat adv) (lex "however")))))
                                  (proc ((type material) (lex "open")))
                                  (partic ((agent ((cat proper)
                                                   (animate yes)
                                                   (gender feminine)
                                                   (lex "Ruth")))
                                           (affected ((cat common)))))))))
            (attribute ((cat ap) (lex "tired")))))))

(def-test par-the-letter-that-ruth-opened-however-is-tired
  "The letter that Ruth opened, however, is tired."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common)
                      (lex "letter")
                      (animate no)
                      (qualifier ((cat clause)
                                  (mood relative)
                                  (restrictive yes)
                                  (scope {^ partic affected})
                                  (tense past)
                                  (relaters ((time ((cat adv)
                                                    (lex "however")
                                                    (position end)))))
                                  (proc ((type material) (lex "open")))
                                  (partic ((agent ((cat proper)
                                                   (animate yes)
                                                   (gender feminine)
                                                   (lex "Ruth")))
                                           (affected ((cat common)))))))))
            (attribute ((cat ap) (lex "tired")))))))

(def-test par-peter-wants-however-to-sleep
  "Peter wants, however, to sleep."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "want")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (mood infinitive)
                         (controlled {^ partic agent})
                         (relaters ((time ((cat adv) (lex "however") (position middle)))))
                         (proc ((type material) (effective no) (lex "sleep")))
                         (partic ((agent ((index {^4 processor index})))))))))))

(def-test par-peter-knows-what-ruth-however-opened
  "Peter knows what Ruth, however, opened."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (phenomenon ((cat clause)
                         (tense past)
                         (mood wh-nominal)
                         (scope {^ partic affected})
                         (relaters ((time ((cat adv) (lex "however") (position middle)))))
                         (proc ((type material) (lex "open")))
                         (partic ((agent ((cat proper)
                                          (animate yes)
                                          (gender feminine)
                                          (lex "Ruth")))
                                  (affected ((cat common) (lex "letter")))))))))))

(def-test par-ruth-slept-because-peter-however-opened-the-letter
  "Ruth slept because Peter, however, opened the letter."
  ((cat clause)
   (tense past)
   (circum ((reason ((cat clause)
                     (mood bound-adverbial)
                     (binder ((lex "because")))
                     (relaters ((time ((cat adv) (lex "however") (position middle)))))
                     (tense past)
                     (proc ((type material) (lex "open")))
                     (partic ((agent ((cat proper)
                                      (animate yes)
                                      (gender masculine)
                                      (lex "Peter")))
                              (affected ((cat common) (lex "letter")))))))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-ruth-slept-and-peter-however-didnt-sleep
  "Ruth slept and Peter, however, didn't sleep."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))))))
               ((cat clause)
                (tense past)
                (relaters ((time ((cat adv) (lex "however") (position middle)))))
                (polarity negative)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter"))))))))))

(def-test par-ruth-slept-but-however-peter-didnt-sleep
  "Ruth slept but, however, Peter didn't sleep."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "but")))
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))))))
               ((cat clause)
                (tense past)
                (relaters ((time ((cat adv) (lex "however")))))
                (polarity negative)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter"))))))))))

(def-test par-ruth-slept-and-peter-slept-however
  "Ruth slept and Peter slept, however."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (relaters ((time ((cat adv) (lex "however") (position end)))))
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter"))))))))))

(def-test par-however-ruth-slept-and-peter-slept
  "However, Ruth slept and Peter slept."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (relaters ((time ((cat adv) (lex "however")))))
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter"))))))))))

(def-test par-of-course-ruth-slept-and-peter-slept
  "Of course, Ruth slept and Peter slept."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (relaters ((comment ((cat pp)
                        (prep ((lex "of")))
                        (np ((cat common) (determiner none) (lex "course")))))))
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter"))))))))))

(def-test par-refused-conj-middle
  "<fail>"
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter"))))))))))

(def-test par-refused-conj-aux
  "<fail>"
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (relaters ((time ((cat adv) (lex "however") (position after-auxiliary)))))
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter"))))))))))

(def-test par-refused-conj-pre-adverb
  "<fail>"
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (pre-adverb ((lex "probably")))
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter"))))))))))

(def-test par-refused-conj-adverb
  "<fail>"
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (adverb ((lex "probably")))
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter"))))))))))

(def-test par-refused-conj-circum
  "<fail>"
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (circum ((time ((cat pp)
                   (prep ((lex "on")))
                   (np ((cat proper) (lex "Monday")))
                   (position middle)))))
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter"))))))))))

(def-test par-ruth-slept-and-peter-however-did-not-vpe
  "Ruth slept and Peter, however, did not."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))))))
               ((cat clause)
                (tense past)
                (relaters ((time ((cat adv) (lex "however") (position middle)))))
                (polarity negative)
                (verb-phrase-ellipsis yes)
                (formality formal)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter"))))))))))

(def-test par-peter-didnt-however
  "Peter didn't, however."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position after-auxiliary)))))
   (polarity negative)
   (verb-phrase-ellipsis yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))))

(def-test par-peter-however-did
  "Peter, however, did."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position after-auxiliary)))))
   (verb-phrase-ellipsis yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))))

(def-test par-peter-however-did-middle
  "Peter, however, did."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (verb-phrase-ellipsis yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))))

(def-test par-refused-imperative
  "<fail>"
  ((cat clause)
   (mood imperative)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-open-the-letter-however
  "Open the letter, however."
  ((cat clause)
   (mood imperative)
   (relaters ((time ((cat adv) (lex "however") (position end)))))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-of-course-open-the-letter
  "Of course, open the letter."
  ((cat clause)
   (mood imperative)
   (relaters ((comment ((cat pp)
                        (prep ((lex "of")))
                        (np ((cat common) (determiner none) (lex "course")))))))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-dont-however-open-the-letter
  "Don't, however, open the letter."
  ((cat clause)
   (mood imperative)
   (polarity negative)
   (relaters ((time ((cat adv) (lex "however") (position after-auxiliary)))))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-refused-imperative-aux
  "<fail>"
  ((cat clause)
   (mood imperative)
   (relaters ((time ((cat adv) (lex "however") (position after-auxiliary)))))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-however-open-the-letter
  "However, open the letter."
  ((cat clause)
   (mood imperative)
   (relaters ((time ((cat adv) (lex "however")))))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-ruth-however-slept-didnt-she
  "Ruth, however, slept, didn't she?"
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-ruth-slept-however-didnt-she
  "Ruth slept, however, didn't she?"
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position end)))))
   (tag yes)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-only-ruth-however-slept
  "Only Ruth, however, slept."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (focusing-1 ((lex "only") (on {^2 partic agent})))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-ruth-however-only-opened-the-letter
  "Ruth, however, only opened the letter."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (focusing-1 ((lex "only") (on {^2 partic affected})))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-ruth-has-however-also-opened-the-letter
  "Ruth has, however, also opened the letter."
  ((cat clause)
   (tense present-perfect)
   (relaters ((time ((cat adv) (lex "however") (position after-auxiliary)))))
   (focusing-1 ((lex "also") (on {^2 partic affected})))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-ruth-slept-too-however
  "Ruth slept too, however."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position end)))))
   (focusing-1 ((lex "too") (on {^2 partic agent})))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-peter-said-however-ruth-slept
  "Peter said, ``However, Ruth slept.''"
  ((cat clause)
   (tense past)
   (proc ((type verbal) (lex "say")))
   (partic ((sayer ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (verbalization ((cat clause)
                            (tense past)
                            (relaters ((time ((cat adv) (lex "however")))))
                            (proc ((type material) (effective no) (lex "sleep")))
                            (partic ((agent ((cat proper)
                                             (animate yes)
                                             (gender feminine)
                                             (lex "Ruth")))))
                            (quoted yes)))))))

(def-test par-peter-said-ruth-however-slept
  "Peter said, ``Ruth, however, slept.''"
  ((cat clause)
   (tense past)
   (proc ((type verbal) (lex "say")))
   (partic ((sayer ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (verbalization ((cat clause)
                            (tense past)
                            (relaters ((time ((cat adv) (lex "however") (position middle)))))
                            (proc ((type material) (effective no) (lex "sleep")))
                            (partic ((agent ((cat proper)
                                             (animate yes)
                                             (gender feminine)
                                             (lex "Ruth")))))
                            (quoted yes)))))))

(def-test par-ruth-and-peter-however-slept
  "Ruth and Peter, however, slept."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat np)
                    (complex conjunction)
                    (distinct ~(((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))
                                ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter"))))))))))

(def-test par-ruth-my-sister-however-slept
  "Ruth, my sister, however, slept."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat np)
                    (complex apposition)
                    (restrictive no)
                    (distinct ~(((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))
                                ((cat common)
                                 (lex "sister")
                                 (possessor ((cat personal-pronoun) (person first))))))))))))

(def-test par-ruth-however-slept-parentheses
  "Ruth (however) slept."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv)
                     (lex "however")
                     (position middle)
                     (punctuation ((before "(") (after ")")))))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-ruth-however-slept-dashes
  "Ruth -- however -- slept."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv)
                     (lex "however")
                     (position middle)
                     (punctuation ((before "--") (after "--")))))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-ruth-slept-however-dashes
  "Ruth slept -- however."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv)
                     (lex "however")
                     (position end)
                     (punctuation ((before "--") (after "--")))))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-ruth-i-think-slept-parentheses
  "Ruth (I think) slept."
  ((cat clause)
   (tense past)
   (relaters ((comment ((cat clause)
                        (proc ((type mental) (lex "think")))
                        (partic ((processor ((cat personal-pronoun) (person first)))
                                 (phenomenon none)))
                        (punctuation ((before "(") (after ")")))))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-did-ruth-open-the-letter-however
  "Did Ruth open the letter -- however?"
  ((cat clause)
   (tense past)
   (mood yes-no)
   (relaters ((time ((cat adv)
                     (lex "however")
                     (position end)
                     (punctuation ((before "--") (after "--")))))))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-saturday-however-ruth-slept
  "Saturday -- However, Ruth slept."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however")))))
   (circum ((time ((cat date) (day-name ((lex "Saturday")))))))
   (headers ((1 {^2 circum time})))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-saturday-ruth-however-slept
  "Saturday -- Ruth, however, slept."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (circum ((time ((cat date) (day-name ((lex "Saturday")))))))
   (headers ((1 {^2 circum time})))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-saturday-of-course-ruth-slept
  "Saturday -- Of course, Ruth slept."
  ((cat clause)
   (tense past)
   (relaters ((comment ((cat pp)
                        (prep ((lex "of")))
                        (np ((cat common) (determiner none) (lex "course")))
                        (position front)))))
   (circum ((time ((cat date) (day-name ((lex "Saturday")))))))
   (headers ((1 {^2 circum time})))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-ruth-on-monday-slept
  "Ruth, on Monday, slept."
  ((cat clause)
   (tense past)
   (circum ((time ((cat pp)
                   (prep ((lex "on")))
                   (np ((cat proper) (lex "Monday")))
                   (position middle)))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-ruth-has-on-monday-opened-the-letter
  "Ruth has, on Monday, opened the letter."
  ((cat clause)
   (tense present-perfect)
   (circum ((time ((cat pp)
                   (prep ((lex "on")))
                   (np ((cat proper) (lex "Monday")))
                   (position after-auxiliary)))))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-ruth-on-monday-slept-in-the-garden
  "Ruth, on Monday, slept in the garden."
  ((cat clause)
   (tense past)
   (circum ((time ((cat pp)
                   (prep ((lex "on")))
                   (np ((cat proper) (lex "Monday")))
                   (position middle)))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-ruth-when-peter-opened-the-letter-slept
  "Ruth, when Peter opened the letter, slept."
  ((cat clause)
   (tense past)
   (circum ((time ((cat clause)
                   (position middle)
                   (tense past)
                   (mood bound-adverbial)
                   (binder ((lex "when")))
                   (proc ((type material) (lex "open")))
                   (partic ((agent ((cat proper)
                                    (animate yes)
                                    (gender masculine)
                                    (lex "Peter")))
                            (affected ((cat common) (lex "letter")))))))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-ruth-because-she-was-tired-slept
  "Ruth, because she was tired, slept."
  ((cat clause)
   (tense past)
   (circum ((reason ((cat clause)
                     (position middle)
                     (mood bound-adverbial)
                     (binder ((lex "because")))
                     (tense past)
                     (proc ((type ascriptive)))
                     (partic ((carrier ((cat personal-pronoun)
                                        (gender feminine)
                                        (animate yes)))
                              (attribute ((cat ap) (lex "tired")))))))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-ruth-on-monday-slept-pre-adverb
  "Ruth on Monday slept."
  ((cat clause)
   (tense past)
   (pre-adverb {^ circum time})
   (circum ((time ((cat pp)
                   (prep ((lex "on")))
                   (np ((cat proper) (lex "Monday")))
                   (position middle)))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-refused-time-and-however
  "<fail>"
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position middle)))))
   (circum ((time ((cat pp)
                   (prep ((lex "on")))
                   (np ((cat proper) (lex "Monday")))
                   (position middle)))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-what-on-monday-did-ruth-open
  "What, on Monday, did Ruth open?"
  ((cat clause)
   (tense past)
   (mood wh)
   (scope {^ partic affected})
   (circum ((time ((cat pp)
                   (prep ((lex "on")))
                   (np ((cat proper) (lex "Monday")))
                   (position middle)))))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-when-did-ruth-sleep
  "When did Ruth sleep?"
  ((cat clause)
   (tense past)
   (mood wh)
   (scope {^ circum time})
   (circum ((time ((cat pp)
                   (prep ((lex "on")))
                   (np ((cat proper) (lex "Monday")))
                   (position middle)))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-this-letter-peter-is-open
  "This letter, Peter, is open."
  ((cat clause)
   (addressee ((cat proper)
               (animate yes)
               (gender masculine)
               (lex "Peter")
               (position middle)))
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common) (distance near) (lex "letter")))
            (attribute ((cat ap) (lex "open")))))))

(def-test par-did-you-peter-sleep
  "Did you, Peter, sleep?"
  ((cat clause)
   (tense past)
   (mood yes-no)
   (addressee ((cat proper)
               (animate yes)
               (gender masculine)
               (lex "Peter")
               (position middle)))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat personal-pronoun) (person second)))))))

(def-test par-peter-ruth-slept
  "Peter, Ruth slept."
  ((cat clause)
   (tense past)
   (addressee ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-ruth-slept-peter
  "Ruth slept, Peter."
  ((cat clause)
   (tense past)
   (addressee ((cat proper) (animate yes) (gender masculine) (lex "Peter") (position end)))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-ruth-slept-however-peter
  "Ruth slept, however, Peter."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat adv) (lex "however") (position end)))))
   (addressee ((cat proper) (animate yes) (gender masculine) (lex "Peter") (position end)))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-ruth-alas-slept
  "Ruth, alas, slept."
  ((cat clause)
   (tense past)
   (interjection ((lex "alas") (position middle)))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-alas-ruth-slept
  "Alas, Ruth slept."
  ((cat clause)
   (tense past)
   (interjection ((lex "alas")))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-ruth-slept-alas
  "Ruth slept, alas."
  ((cat clause)
   (tense past)
   (interjection ((lex "alas") (position end)))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-alas-however-ruth-slept
  "Alas, however, Ruth slept."
  ((cat clause)
   (tense past)
   (interjection ((lex "alas")))
   (relaters ((time ((cat adv) (lex "however")))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-refused-emphatic
  "<fail>"
  ((cat clause)
   (tense past)
   (interjection ((lex "alas") (emphatic yes) (position middle)))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-alas-however-ruth-slept-emphatic-interjection
  "Alas! However, Ruth slept."
  ((cat clause)
   (tense past)
   (interjection ((lex "alas") (emphatic yes)))
   (relaters ((time ((cat adv) (lex "however")))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-refused-response
  "<fail>"
  ((cat clause)
   (tense past)
   (response ((lex "yes") (position middle)))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-ruth-however-slept-pre-adverb
  "Ruth, however, slept."
  ((cat clause)
   (tense past)
   (pre-adverb ((cat adv) (lex "however") (punctuation ((before ",") (after ",")))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

(def-test par-ruth-has-however-opened-the-letter-adverb
  "Ruth has, however, opened the letter."
  ((cat clause)
   (tense present-perfect)
   (adverb ((cat adv) (lex "however") (punctuation ((before ",") (after ",")))))
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))))

(def-test par-ruth-slept-however-final
  "Ruth slept, however."
  ((cat clause)
   (tense past)
   (final-adverbial ((cat adv) (lex "however") (punctuation ((before ",") (after ",")))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))))

;; ============================================================
;; ADVERBIALS
;; ============================================================
;; time2 and location2: a second time or place.
;; At the end a co-event has a comma only if it is a clause without a binder.
;; A disjunct has a comma on both sides, but none before a period.
;; More categories for manner, means, comparison, co-event, addition, result, distance and
;; for the time of relaters.  code/adverbial.lisp.

(def-test circum-time2
  "Ruth slept on Monday at noon."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (lex "Ruth")))))
   (circum ((time ((cat pp)
                   (position end)
                   (prep ((lex "on")))
                   (np ((cat proper) (lex "Monday")))))
            (time2 ((cat pp)
                    (position end)
                    (prep ((lex "at")))
                    (np ((cat common) (determiner none) (lex "noon")))))))))

(def-test circum-time2-front
  "On Monday, Ruth slept at noon."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (lex "Ruth")))))
   (circum ((time ((cat pp)
                   (prep ((lex "at")))
                   (np ((cat common) (determiner none) (lex "noon")))))
            (time2 ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))))

(def-test circum-location2
  "Ruth slept in a cafe in Paris."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (lex "Ruth")))))
   (circum ((location ((cat pp)
                       (position end)
                       (prep ((lex "in")))
                       (np ((cat common) (definite no) (lex "cafe")))))
            (location2 ((cat pp)
                        (position end)
                        (prep ((lex "in")))
                        (np ((cat proper) (lex "Paris")))))))))

(def-test circum-location-list
  "Ruth slept in a cafe in Paris."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (lex "Ruth")))))
   (circum ((location ((cat list)
                       (distinct ~(((cat pp)
                                    (prep ((lex "in")))
                                    (np ((cat common) (definite no) (lex "cafe"))))
                                   ((cat pp)
                                    (prep ((lex "in")))
                                    (np ((cat proper) (lex "Paris"))))))))))))

(def-test circum-relater-np
  "This time, Ruth slept."
  ((cat clause)
   (tense past)
   (relaters ((time ((cat common) (distance near) (lex "time")))))
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (lex "Ruth")))))))

(def-test circum-distance
  "Ruth ran far."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "run")))
   (partic ((agent ((cat proper) (lex "Ruth")))))
   (pred-modif ((distance ((cat adv) (lex "far")))))))

(def-test circum-co-event-pp
  "With her back to the door, Ruth opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (lex "Ruth"))) (affected ((cat common) (lex "letter")))))
   (circum ((co-event ((cat pp)
                       (position front)
                       (np ((cat common)
                            (lex "back")
                            (possessor ((cat personal-pronoun) (gender feminine)))
                            (qualifier ((cat pp)
                                        (prep ((lex "to")))
                                        (np ((cat common) (lex "door")))))))))))))

(def-test circum-co-event-binder
  "Ruth opened the letter without reading it."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (circum ((co-event ((cat clause)
                       (mood present-participle)
                       (binder ((lex "without")))
                       (controlled {^ partic agent})
                       (proc ((type material) (lex "read")))
                       (partic ((agent ((index {^5 partic agent index})))
                                (affected ((cat personal-pronoun) (gender neuter)))))))))))

(def-test circum-co-event-participle
  "Ruth sat in the garden, reading a letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sit")))
   (partic ((agent ((cat proper) (gender feminine) (lex "Ruth")))))
   (circum ((location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))
            (co-event ((cat clause)
                       (mood present-participle)
                       (position end)
                       (controlled {^ partic agent})
                       (proc ((type material) (lex "read")))
                       (partic ((agent ((index {^5 partic agent index})))
                                (affected ((cat common) (definite no) (lex "letter")))))))))))

(def-test circum-co-event-pp-end
  "Ruth opened the letter with her back to the door."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (lex "Ruth"))) (affected ((cat common) (lex "letter")))))
   (circum ((co-event ((cat pp)
                       (position end)
                       (np ((cat common)
                            (lex "back")
                            (possessor ((cat personal-pronoun) (gender feminine)))
                            (qualifier ((cat pp)
                                        (prep ((lex "to")))
                                        (np ((cat common) (lex "door")))))))))))))

(def-test circum-co-event-habitual
  "Ruth sings whenever she's happy."
  ((cat clause)
   (proc ((type material) (effective no) (lex "sing")))
   (partic ((agent ((cat proper)
                    (gender feminine)
                    (lex "Ruth")
                    (index ((gender feminine)))))))
   (circum ((co-event ((cat clause)
                       (habitual yes)
                       (position end)
                       (proc ((type ascriptive)))
                       (partic ((carrier ((cat personal-pronoun)
                                          (index {^5 partic agent index})))
                                (attribute ((cat ap) (lex "happy")))))))))))

(def-test circum-co-event-comma
  "Ruth opened the letter, without reading it."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (circum ((co-event ((cat clause)
                       (mood present-participle)
                       (binder ((lex "without")))
                       (punctuation ((before ",")))
                       (controlled {^ partic agent})
                       (proc ((type material) (lex "read")))
                       (partic ((agent ((index {^5 partic agent index})))
                                (affected ((cat personal-pronoun) (gender neuter)))))))))))

(def-test disjunct-comma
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
                                                      (np ((cat common) (lex "noise")))))))))))
            (affected ((cat common) (lex "letter")))))))

(def-test disjunct-comma-conjunction
  "Ruth waited, in spite of the noise, and Peter left."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (distinct ~(((tense past)
                (proc ((type material) (effective no) (lex "wait")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")))))
                (circum ((concession ((cat pp) (np ((cat common) (lex "noise"))))))))
               ((tense past)
                (proc ((type material) (effective no) (lex "leave")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter"))))))))))

(def-test circum-origin
  "Ruth called Peter from Paris."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "call")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
   (circum ((origin ((cat pp) (np ((cat proper) (lex "Paris")))))))))

(def-test circum-addition-adverb
  "Ruth slept too."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (lex "Ruth")))))
   (circum ((addition ((cat adv) (lex "too")))))))

(def-test circum-addition-too
  "Ruth slept yesterday too."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (lex "Ruth")))))
   (circum ((time ((cat adv) (lex "yesterday"))) (addition ((cat adv) (lex "too")))))))

(def-test circum-means-possessor
  "Ruth came by her car."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "come")))
   (partic ((agent ((cat proper) (lex "Ruth")))))
   (pred-modif ((means ((cat pp)
                        (np ((cat common)
                             (possessor ((cat personal-pronoun) (gender feminine)))
                             (lex "car")))))))))

(def-test circum-means-definite
  "Ruth came by the noon train."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "come")))
   (partic ((agent ((cat proper) (lex "Ruth")))))
   (pred-modif ((means ((cat pp)
                        (np ((cat common)
                             (definite yes)
                             (classifier ((lex "noon")))
                             (lex "train")))))))))

(def-test circum-manner-np
  "Ruth opened the letter this way."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (lex "Ruth"))) (affected ((cat common) (lex "letter")))))
   (circum ((manner ((cat common) (distance near) (lex "way")))))))

(def-test circum-manner-participle
  "Ruth left smiling."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "leave")))
   (partic ((agent ((cat proper) (lex "Ruth")))))
   (circum ((manner ((cat clause)
                     (mood present-participle)
                     (proc ((type material) (effective no) (lex "smile")))
                     (controlled {^ partic agent})
                     (partic ((agent ((index {^5 partic agent index})))))))))))

(def-test circum-manner-as
  "Ruth slept as she'd promised."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (lex "Ruth")))))
   (circum ((manner ((cat clause)
                     (mood bound-adverbial)
                     (tense past-perfect)
                     (proc ((type material) (effective no) (lex "promise")))
                     (partic ((agent ((cat personal-pronoun) (gender feminine)))))))))))

(def-test circum-comparison
  "Ruth sings like a bird."
  ((cat clause)
   (proc ((type material) (effective no) (lex "sing")))
   (partic ((agent ((cat proper) (lex "Ruth")))))
   (pred-modif ((comparison ((cat pp) (np ((cat common) (definite no) (lex "bird")))))))))

(def-test circum-result-infinitive
  "Ruth woke, only to lose the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "wake")))
   (partic ((agent ((cat proper) (lex "Ruth")))))
   (circum ((result ((cat clause)
                     (mood to-infinitive)
                     (binder ((lex "only")))
                     (proc ((type material) (lex "lose")))
                     (partic ((affected ((cat common) (lex "letter")))))))))))

(def-test locative-attribute
  "Ruth went home alone."
  ((cat clause)
   (tense past)
   (proc ((type composite) (relation-type locative) (lex "go")))
   (partic ((agent ((cat proper) (lex "Ruth")))
            (location ((cat adv) (lex "home")))
            (attribute ((cat ap) (lex "alone")))))))

(def-test locative-attribute-pp
  "Ruth arrived in Paris tired."
  ((cat clause)
   (tense past)
   (proc ((type composite) (relation-type locative) (lex "arrive")))
   (partic ((agent ((cat proper) (lex "Ruth")))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat proper) (lex "Paris")))))
            (attribute ((cat ap) (lex "tired")))))))

;; ============================================================
;; THE PLACES OF ADVERBIALS
;; ============================================================
;; A path puts a role of circum in a place: in front (front-adverbial-1, front-adverbial-2), in the
;; middle (pre-adverb, adverb, internal-adverb, post-adverb, mid-adverbial) or at the end
;; (end-adverbial-1 ... end-adverbial-5, final-adverbial).  The other roles take the places that
;; are free.  The clause fails if a role is in two places, and if the path leads to anything but a
;; role of its circum.  code/adverbial.lisp.

(def-test place-end
  "Ruth slept yesterday in the kitchen."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat adv) (lex "yesterday")))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "kitchen")))))))
   (end-adverbial-1 {^ circum time})
   (end-adverbial-2 {^ circum location})))

(def-test place-end-other
  "Ruth slept in the kitchen yesterday."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat adv) (lex "yesterday")))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "kitchen")))))))
   (end-adverbial-1 {^ circum location})
   (end-adverbial-2 {^ circum time})))

(def-test place-end-three
  "Ruth worked in the garden with Peter on Monday."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "work")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))
            (accompaniment ((cat pp)
                            (prep ((lex "with")))
                            (np ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter")))))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))))
   (end-adverbial-1 {^ circum location})
   (end-adverbial-2 {^ circum accompaniment})
   (end-adverbial-3 {^ circum time})))

(def-test place-end-first
  "In the kitchen, Ruth slept yesterday."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat adv) (lex "yesterday")))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "kitchen")))))))
   (end-adverbial-1 {^ circum time})))

(def-test place-end-second
  "Ruth slept in the kitchen yesterday."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat adv) (lex "yesterday")))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "kitchen")))))))
   (end-adverbial-2 {^ circum time})))

(def-test place-end-position
  "Ruth slept yesterday in the kitchen."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat adv) (lex "yesterday")))
            (location ((cat pp)
                       (prep ((lex "in")))
                       (np ((cat common) (lex "kitchen")))
                       (position end)))))
   (end-adverbial-1 {^ circum time})))

(def-test place-end-pred-modif
  "Ruth went to Paris by train on Monday."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "go")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (pred-modif ((destination ((cat pp)
                              (prep ((lex "to")))
                              (np ((cat proper) (lex "Paris")))))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))
            (means ((cat pp)
                    (prep ((lex "by")))
                    (np ((cat common) (determiner none) (lex "train")))))))
   (end-adverbial-2 {^ circum means})
   (end-adverbial-3 {^ circum time})))

(def-test place-end-final
  "Ruth slept in the kitchen yesterday."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat adv) (lex "yesterday")))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "kitchen")))))))
   (final-adverbial {^ circum time})))

(def-test place-end-all
  "Ruth slept quietly for two hours with Peter in the kitchen on Monday, only to lose the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "kitchen")))))
            (accompaniment ((cat pp)
                            (prep ((lex "with")))
                            (np ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter")))))
            (duration ((cat pp)
                       (prep ((lex "for")))
                       (np ((cat measure) (quantity ((value 2))) (unit ((lex "hour")))))))
            (manner ((cat adv) (lex "quietly")))
            (result ((cat clause)
                     (mood to-infinitive)
                     (binder ((lex "only")))
                     (controlled {^ partic agent})
                     (proc ((type material) (lex "lose")))
                     (partic ((agent ((index {^4 partic agent index})))
                              (affected ((cat common) (lex "letter")))))))))
   (end-adverbial-1 {^ circum manner})
   (end-adverbial-2 {^ circum duration})
   (end-adverbial-3 {^ circum accompaniment})
   (end-adverbial-4 {^ circum location})
   (end-adverbial-5 {^ circum time})))

(def-test place-front
  "In the kitchen, Ruth slept on Monday."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "kitchen")))))))
   (front-adverbial-1 {^ circum location})))

(def-test place-front-two
  "On Monday, in the kitchen, Ruth slept."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "kitchen")))))))
   (front-adverbial-1 {^ circum time})
   (front-adverbial-2 {^ circum location})))

(def-test place-front-two-other
  "In the kitchen, on Monday, Ruth slept."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "kitchen")))))))
   (front-adverbial-1 {^ circum location})
   (front-adverbial-2 {^ circum time})))

(def-test place-front-end
  "On Monday, Ruth worked in the garden with Peter."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "work")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))
            (accompaniment ((cat pp)
                            (prep ((lex "with")))
                            (np ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter")))))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))))
   (front-adverbial-1 {^ circum time})
   (end-adverbial-1 {^ circum location})
   (end-adverbial-2 {^ circum accompaniment})))

(def-test place-front-relater
  "On Monday, however, Ruth slept."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (relaters ((time ((lex "however")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))
   (front-adverbial-1 {^ circum time})))

(def-test place-front-after-relater
  "However, on Monday, Ruth slept."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (relaters ((time ((lex "however")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))
   (front-adverbial-2 {^ circum time})))

(def-test place-front-position
  "However, on Monday, Ruth slept."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (relaters ((time ((lex "however")))))
   (circum ((time ((cat pp)
                   (prep ((lex "on")))
                   (np ((cat proper) (lex "Monday")))
                   (position front)))))))

(def-test place-relater-two
  "However, Ruth slept in the kitchen on Monday."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (relaters ((time ((lex "however")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "kitchen")))))))))

(def-test place-front-result
  "Hence, Ruth slept."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((result ((cat adv) (lex "hence") (position front)))))))

(def-test place-adverb
  "Ruth often slept in the kitchen."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((frequency ((cat adv) (lex "often")))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "kitchen")))))))
   (adverb {^ circum frequency})))

(def-test place-pre-adverb
  "Ruth often has slept in the kitchen."
  ((cat clause)
   (tense present-perfect)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((frequency ((cat adv) (lex "often")))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "kitchen")))))))
   (pre-adverb {^ circum frequency})))

(def-test place-mid
  "Peter told Ruth yesterday that Bo left."
  ((cat clause)
   (tense past)
   (proc ((type verbal) (lex "tell")))
   (partic ((sayer ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (addressee ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (verbalization ((cat clause)
                            (tense past)
                            (proc ((type material) (effective no) (lex "leave")))
                            (partic ((agent ((cat proper)
                                             (animate yes)
                                             (gender masculine)
                                             (lex "Bo")))))))))
   (circum ((time ((cat adv) (lex "yesterday")))))
   (mid-adverbial {^ circum time})))

(def-test place-mid-object
  "Ruth opened yesterday the letter that Peter had sent."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common)
                       (lex "letter")
                       (qualifier ((cat clause)
                                   (mood relative)
                                   (tense past-perfect)
                                   (scope {^ partic affected})
                                   (proc ((type material) (lex "send")))
                                   (partic ((agent ((cat proper)
                                                    (animate yes)
                                                    (gender masculine)
                                                    (lex "Peter")))
                                            (affected ((cat common)))))))))))
   (circum ((time ((cat adv) (lex "yesterday")))))
   (mid-adverbial {^ circum time})))

(def-test place-mid-passive
  "The letter was opened yesterday by Ruth."
  ((cat clause)
   (tense past)
   (proc ((type material) (voice passive) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (circum ((time ((cat adv) (lex "yesterday")))))
   (mid-adverbial {^ circum time})))

(def-test place-mid-quoted
  "``The letter is open,'' said Ruth yesterday in the kitchen."
  ((cat clause)
   (tense past)
   (verb-fronted yes)
   (proc ((type verbal) (lex "say")))
   (partic ((sayer ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (verbalization ((cat clause)
                            (quoted yes)
                            (position front)
                            (proc ((type ascriptive)))
                            (partic ((carrier ((cat common) (lex "letter")))
                                     (attribute ((cat ap) (lex "open")))))))))
   (circum ((time ((cat adv) (lex "yesterday")))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "kitchen")))))))
   (mid-adverbial {^ circum time})
   (end-adverbial-1 {^ circum location})))

(def-test place-disjunct
  "Ruth slept, in contrast to Peter, in the garden."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((contrast ((cat pp)
                       (np ((cat proper) (animate yes) (gender masculine) (lex "Peter")))))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))))
   (end-adverbial-1 {^ circum contrast})
   (end-adverbial-2 {^ circum location})))

(def-test place-c5
  "Bo often runs home this way now."
  ((cat clause)
   (proc ((type material) (effective no) (lex "run")))
   (partic ((agent ((cat proper) (animate yes) (gender masculine) (lex "Bo")))))
   (circum ((frequency ((cat adv) (lex "often"))) (time ((cat adv) (lex "now")))))
   (adverb {^ circum frequency})
   (end-adverbial-1 ((cat adv) (lex "home")))
   (end-adverbial-2 ((cat common) (distance near) (lex "way")))
   (end-adverbial-3 {^ circum time})))

(def-test place-c26
  "Rather than panicking, when in doubt, concerning his position, Bo cautiously retreated five miles towards where he came from."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "retreat")))
   (partic ((agent ((cat basic-proper) (lex "Bo") (gender masculine)))))
   (pred-modif ((distance ((cat measure) (quantity ((value 5))) (unit ((lex "mile")))))
                (destination ((cat clause)
                              (mood bound-adverbial)
                              (tense past)
                              (binder ((lex "towards where")))
                              (proc ((type material) (effective no) (lex "come from")))
                              (partic ((agent ((cat personal-pronoun)
                                               (index {^5 partic agent index})))))))))
   (circum ((time ((cat clause)
                   (mood verbless)
                   (controlled {^ partic carrier})
                   (proc ((type ascriptive)))
                   (partic ((carrier ((index {^5 partic agent index})))
                            (attribute ((cat pp)
                                        (prep ((lex "in")))
                                        (np ((cat common)
                                             (denotation zero-article-thing)
                                             (lex "doubt")))))))
                   (circum ((matter ((cat pp)
                                     (prep ((lex "concerning")))
                                     (np ((cat common)
                                          (possessor ((cat personal-pronoun)
                                                      (index {^5 partic carrier index})))
                                          (head ((lex "position")))))))))))
            (manner ((cat adv) (lex "cautiously")))
            (substitution ((cat clause)
                           (mood present-participle)
                           (controlled {^ partic processor})
                           (proc ((type mental) (transitive no) (lex "panic")))
                           (partic ((processor ((index {^5 partic agent index})))))))))
   (front-adverbial-1 {^ circum substitution})
   (front-adverbial-2 {^ circum time})
   (adverb {^ circum manner})))

(def-test place-question
  "When did Ruth work in the garden with Peter?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ circum time})
   (proc ((type material) (effective no) (lex "work")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))
            (accompaniment ((cat pp)
                            (prep ((lex "with")))
                            (np ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter")))))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))))
   (end-adverbial-1 {^ circum location})
   (end-adverbial-2 {^ circum accompaniment})))

(def-test place-question-yes-no
  "Did Ruth sleep yesterday in the kitchen?"
  ((cat clause)
   (mood yes-no)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat adv) (lex "yesterday")))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "kitchen")))))))
   (end-adverbial-1 {^ circum time})
   (end-adverbial-2 {^ circum location})))

(def-test place-question-subject
  "Who often opened the box in the kitchen?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic agent})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common) (animate yes))) (affected ((cat common) (lex "box")))))
   (circum ((frequency ((cat adv) (lex "often")))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "kitchen")))))))
   (adverb {^ circum frequency})))

(def-test place-question-pre-adverb
  "Who never opened the box?"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic agent})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common) (animate yes))) (affected ((cat common) (lex "box")))))
   (pre-adverb ((lex "never")))))

(def-test place-relative
  "The nurse that slept on Monday in the garden."
  ((cat common)
   (lex "nurse")
   (qualifier ((cat clause)
               (mood relative)
               (tense past)
               (scope {^ partic agent})
               (proc ((type material) (effective no) (lex "sleep")))
               (partic ((agent ((cat common)))))
               (circum ((time ((cat pp)
                               (prep ((lex "on")))
                               (np ((cat proper) (lex "Monday")))))
                        (location ((cat pp)
                                   (prep ((lex "in")))
                                   (np ((cat common) (lex "garden")))))))
               (end-adverbial-1 {^ circum time})
               (end-adverbial-2 {^ circum location})))))

(def-test place-conjunction
  "Ruth slept and Peter left on Monday in the kitchen."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (distinct ~(((tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))))))
               ((tense past)
                (proc ((type material) (effective no) (lex "leave")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter"))))))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "kitchen")))))))
   (end-adverbial-1 {^ circum time})
   (end-adverbial-2 {^ circum location})))

(def-test place-conjunction-relater
  "However, Ruth slept and Peter left in the kitchen on Monday."
  ((cat clause)
   (complex conjunction)
   (conjunction ((lex "and")))
   (distinct ~(((tense past)
                (proc ((type material) (effective no) (lex "sleep")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth"))))))
               ((tense past)
                (proc ((type material) (effective no) (lex "leave")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Peter"))))))))
   (relaters ((time ((lex "however")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "kitchen")))))))))

(def-test place-conjunction-imperative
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

(def-test place-header
  "Saturday -- Ruth slept in the kitchen."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat date) (day-name ((lex "Saturday")))))
            (location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "kitchen")))))))
   (headers ((1 {^2 circum time})))))

(def-test place-header-relater
  "Saturday -- Then Ruth slept."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat date) (day-name ((lex "Saturday"))) (position header)))))
   (relaters ((cond ((lex "then")))))))

(def-test place-roles-together
  "Ruth slept on Monday."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))
            (frequency {^ time})))))

(def-test place-twice
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))
   (front-adverbial-1 {^ circum time})
   (end-adverbial-1 {^ circum time})))

(def-test place-twice-end
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))
   (end-adverbial-1 {^ circum time})
   (end-adverbial-2 {^ circum time})))

(def-test place-twice-middle
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((frequency ((cat adv) (lex "often")))))
   (adverb {^ circum frequency})
   (end-adverbial-1 {^ circum frequency})))

(def-test place-twice-position
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat pp)
                   (prep ((lex "on")))
                   (np ((cat proper) (lex "Monday")))
                   (position front)))))
   (end-adverbial-1 {^ circum time})))

(def-test place-agent
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))
   (end-adverbial-1 {^ partic agent})))

(def-test place-object
  "<fail>"
  ((cat clause)
   (mood wh)
   (tense past)
   (scope {^ partic agent})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat common) (animate yes))) (affected ((cat common) (lex "box")))))
   (front-adverbial-1 {^ synt-roles object})))

(def-test place-pred-modif
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "go")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (pred-modif ((destination ((cat pp)
                              (prep ((lex "to")))
                              (np ((cat proper) (lex "Paris")))))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))
   (end-adverbial-1 {^ circum time})
   (end-adverbial-2 {^ pred-modif destination})))

(def-test place-relater
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (relaters ((time ((lex "however")))))
   (pre-adverb {^ relaters time})))

(def-test place-circum-np
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))
   (end-adverbial-1 {^ circum time np})))

(def-test place-other-clause
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type verbal) (lex "tell")))
   (partic ((sayer ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (addressee ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (verbalization ((cat clause)
                            (tense past)
                            (proc ((type material) (effective no) (lex "leave")))
                            (partic ((agent ((cat proper)
                                             (animate yes)
                                             (gender masculine)
                                             (lex "Bo")))))
                            (circum ((location ((cat pp)
                                                (prep ((lex "in")))
                                                (np ((cat common) (lex "kitchen")))))))))))
   (circum ((time ((cat adv) (lex "yesterday")))))
   (front-adverbial-1 {^ partic verbalization circum location})))

;; ============================================================
;; FOCUSING ADVERBS
;; ============================================================
;; Only, just, even, also, too, alone.  focusing-1, focusing-2 and focusing-3, with the widest scope
;; first, say what they focus on; the grammar chooses their places.  Inputs that cannot be said as
;; they are given do not unify.  code/focusing.lisp.

(def-test focusing-medial
  "Ruth only opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "only") (on {^2 partic affected})))))

(def-test focusing-just
  "I just wanted a quick look at the draft."
  ((cat clause)
   (tense past)
   (proc ((type mental) (lex "want")))
   (partic ((processor ((cat personal-pronoun) (person first) (number singular)))
            (phenomenon ((cat common)
                         (lex "look")
                         (definite no)
                         (describer ((cat adj) (lex "quick")))
                         (qualifier ((cat pp)
                                     (prep ((lex "at")))
                                     (np ((cat common) (lex "draft")))))))))
   (focusing-1 ((lex "just") (on {^2 partic phenomenon})))))

(def-test focusing-not-just
  "Ruth didn't just open the letter."
  ((cat clause)
   (tense past)
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "just") (on {^2 partic affected})))))

(def-test focusing-just-not
  "Ruth just didn't open the letter."
  ((cat clause)
   (tense past)
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "just") (on {^2 partic affected}) (under-negation no)))))

(def-test focusing-subject-negative
  "Only Ruth didn't open the letter."
  ((cat clause)
   (tense past)
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "only") (on {^2 partic agent})))))

(def-test focusing-passive
  "Only the letter was opened by Ruth."
  ((cat clause)
   (tense past)
   (focus {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "only") (on {^2 partic affected})))))

(def-test focusing-passive-agent
  "The letter was opened only by Ruth."
  ((cat clause)
   (tense past)
   (focus {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "only") (on {^2 partic agent}) (place adjacent)))))

(def-test focusing-passive-medial
  "The letter was only opened by Ruth."
  ((cat clause)
   (tense past)
   (focus {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "only") (on {^2 partic agent})))))

(def-test focusing-part-of-subject
  "Only the old letter was opened by Ruth."
  ((cat clause)
   (tense past)
   (focus {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter") (describer ((cat adj) (lex "old")))))))
   (focusing-1 ((lex "only") (on {^2 partic affected describer})))))

(def-test focusing-time
  "Ruth only opened the letter on Monday."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))
   (focusing-1 ((lex "only") (on {^2 circum time})))))

(def-test focusing-time-adjacent
  "Ruth opened the letter only on Monday."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))
   (focusing-1 ((lex "only") (on {^2 circum time}) (place adjacent)))))

(def-test focusing-time-of-two
  "Ruth only opened the letter in the garden on Monday."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (circum ((location ((cat pp) (prep ((lex "in"))) (np ((cat common) (lex "garden")))))
            (time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))
   (focusing-1 ((lex "only") (on {^2 circum time})))))

(def-test focusing-time-negative
  "Ruth didn't open the letter even on Monday."
  ((cat clause)
   (tense past)
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))
   (focusing-1 ((lex "even") (on {^2 circum time}) (place adjacent)))))

(def-test focusing-time-in-front
  "Even on Monday, Ruth opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (circum ((time ((cat pp)
                   (position front)
                   (prep ((lex "on")))
                   (np ((cat proper) (lex "Monday")))))))
   (focusing-1 ((lex "even") (on {^2 circum time})))))

(def-test focusing-in-loc
  "Ruth slept only in the garden."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((in-loc ((cat common) (lex "garden")))))
   (focusing-1 ((lex "only") (on {^2 circum in-loc}) (place adjacent)))))

(def-test focusing-reason
  "Ruth slept only because the letter was open."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((reason ((cat clause)
                     (tense past)
                     (proc ((type ascriptive)))
                     (partic ((carrier ((cat common) (lex "letter")))
                              (attribute ((cat ap) (lex "open")))))))))
   (focusing-1 ((lex "only") (on {^2 circum reason}) (place adjacent)))))

(def-test focusing-adverb-phrase
  "She slept only recently."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat personal-pronoun)
                    (animate yes)
                    (gender feminine)
                    (index ((concept she)))))))
   (circum ((time ((cat adv) (lex "recently")))))
   (focusing-1 ((lex "only") (on {^2 circum time}) (place adjacent)))))

(def-test focusing-yes-no
  "Did Ruth even open the letter?"
  ((cat clause)
   (tense past)
   (mood yes-no)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "even") (on {^2 proc})))))

(def-test focusing-yes-no-negative
  "Didn't Ruth even open the letter?"
  ((cat clause)
   (tense past)
   (polarity negative)
   (mood yes-no)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "even") (on {^2 proc})))))

(def-test focusing-yes-no-also
  "Didn't Ruth also open the letter?"
  ((cat clause)
   (tense past)
   (polarity negative)
   (mood yes-no)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "also") (on {^2 proc})))))

(def-test focusing-yes-no-subject
  "Did only Ruth open the letter?"
  ((cat clause)
   (tense past)
   (mood yes-no)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "only") (on {^2 partic agent})))))

(def-test focusing-wh
  "What did Ruth only open on Monday?"
  ((cat clause)
   (tense past)
   (mood wh)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (animate no)))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))
   (focusing-1 ((lex "only") (on {^2 circum time})))))

(def-test focusing-wh-subject
  "What did only Ruth open?"
  ((cat clause)
   (tense past)
   (mood wh)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (animate no)))))
   (focusing-1 ((lex "only") (on {^2 partic agent})))))

(def-test focusing-relative
  "The letter that only Ruth opened was open."
  ((cat clause)
   (tense past)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common)
                      (lex "letter")
                      (qualifier ((cat clause)
                                  (mood relative)
                                  (restrictive yes)
                                  (scope {^ partic affected})
                                  (tense past)
                                  (proc ((type material) (lex "open")))
                                  (partic ((agent ((cat proper)
                                                   (animate yes)
                                                   (gender feminine)
                                                   (lex "Ruth")))
                                           (affected ((animate no)))))
                                  (focusing-1 ((lex "only") (on {^2 partic agent})))))))
            (attribute ((cat ap) (lex "open")))))))

(def-test focusing-relative-negative
  "The letter that Ruth just didn't open was open."
  ((cat clause)
   (tense past)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common)
                      (lex "letter")
                      (qualifier ((cat clause)
                                  (mood relative)
                                  (restrictive yes)
                                  (scope {^ partic affected})
                                  (tense past)
                                  (proc ((type material) (lex "open")))
                                  (partic ((agent ((cat proper)
                                                   (animate yes)
                                                   (gender feminine)
                                                   (lex "Ruth")))
                                           (affected ((animate no)))))
                                  (focusing-1 ((lex "just")
                                               (on {^2 proc})
                                               (under-negation no)))
                                  (polarity negative)))))
            (attribute ((cat ap) (lex "open")))))))

(def-test focusing-imperative
  "Don't just open the letter."
  ((cat clause)
   (mood imperative)
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "just") (on {^2 proc})))))

(def-test focusing-perfect
  "Ruth will only have opened the letter."
  ((cat clause)
   (tense future-perfect)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "only") (on {^2 partic affected})))))

(def-test focusing-be
  "Ruth is only a nurse."
  ((cat clause)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat common) (lex "nurse") (definite no)))))
   (focusing-1 ((lex "only") (on {^2 partic attribute})))))

(def-test focusing-be-negative
  "Ruth just isn't a nurse."
  ((cat clause)
   (polarity negative)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (attribute ((cat common) (lex "nurse") (definite no)))))
   (focusing-1 ((lex "just") (on {^2 partic attribute}) (under-negation no)))))

(def-test focusing-existential
  "There was only a letter."
  ((cat clause)
   (tense past)
   (proc ((type existential)))
   (partic ((located ((cat common) (lex "letter") (definite no)))))
   (focusing-1 ((lex "only") (on {^2 partic located})))))

(def-test focusing-also
  "Ruth also opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "also") (on {^2 partic agent})))))

(def-test focusing-also-not
  "Ruth also didn't open the letter."
  ((cat clause)
   (tense past)
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "also") (on {^2 partic affected})))))

(def-test focusing-not-also
  "Ruth didn't also open the letter."
  ((cat clause)
   (tense past)
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "also") (on {^2 partic affected}) (under-negation yes)))))

(def-test focusing-too
  "Ruth opened the letter too."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "too") (on {^2 partic agent})))))

(def-test focusing-as-well
  "Ruth opened the letter as well."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "as well") (on {^2 partic agent})))))

(def-test focusing-too-adjacent
  "Ruth too opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "too") (on {^2 partic agent}) (place adjacent)))))

(def-test focusing-too-before-clause
  "Ruth slept too because the letter was open."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
   (circum ((reason ((cat clause)
                     (tense past)
                     (proc ((type ascriptive)))
                     (partic ((carrier ((cat common) (lex "letter")))
                              (attribute ((cat ap) (lex "open")))))))))
   (focusing-1 ((lex "too") (on {^2 partic agent})))))

(def-test focusing-either
  "Ruth didn't open the letter either."
  ((cat clause)
   (tense past)
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "too") (on {^2 partic agent})))))

(def-test focusing-either-never
  "Ruth never opened the letter either."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "too") (on {^2 partic affected})))
   (adverb ((lex "never")))))

(def-test focusing-alone
  "The manager alone knows the combination."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "know")))
   (partic ((processor ((cat common) (lex "manager")))
            (phenomenon ((cat common) (lex "combination")))))
   (focusing-1 ((lex "alone") (on {^2 partic processor})))))

(def-test focusing-especially
  "She slept, especially on Monday."
  ((cat clause)
   (tense past)
   (proc ((type material) (effective no) (lex "sleep")))
   (partic ((agent ((cat personal-pronoun)
                    (animate yes)
                    (gender feminine)
                    (index ((concept she)))))))
   (circum ((time ((cat pp) (prep ((lex "on"))) (np ((cat proper) (lex "Monday")))))))
   (focusing-1 ((lex "especially") (on {^2 circum time}) (punctuation ((before ",")))))))

(def-test focusing-even-negative
  "He didn't even call."
  ((cat clause)
   (tense past)
   (polarity negative)
   (proc ((type material) (effective no) (lex "call")))
   (partic ((agent ((cat personal-pronoun) (gender masculine)))))
   (focusing-1 ((lex "even") (on {^2 proc})))))

(def-test focusing-even-never
  "Ruth has never even opened the letter."
  ((cat clause)
   (tense present-perfect)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "even") (on {^2 proc})))
   (adverb ((lex "never")))))

(def-test focusing-just-never
  "Ruth has just never opened the letter."
  ((cat clause)
   (tense present-perfect)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "just") (on {^2 proc}) (under-negation no)))
   (adverb ((lex "never")))))

(def-test focusing-with-pre-adverb
  "Ruth probably only opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "only") (on {^2 partic affected})))
   (pre-adverb ((lex "probably")))))

(def-test focusing-with-adverb
  "Ruth has already only opened the letter."
  ((cat clause)
   (tense present-perfect)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "only") (on {^2 partic affected})))
   (adverb ((lex "already")))))

(def-test focusing-with-pre-adverb-not
  "Ruth probably just didn't open the letter."
  ((cat clause)
   (tense past)
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "just") (on {^2 partic affected}) (under-negation no)))
   (pre-adverb ((lex "probably")))))

(def-test focusing-with-np-adverb
  "Ruth opened only almost all the letters."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common)
                       (lex "letter")
                       (total +)
                       (number plural)
                       (adverb ((lex "almost")))))))
   (focusing-1 ((lex "only") (on {^2 partic affected}) (place adjacent)))))

(def-test focusing-conjunction
  "Ruth opened only the letter and the book."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common)
                       (complex conjunction)
                       (distinct ~(((cat common) (lex "letter"))
                                   ((cat common) (lex "book"))))))))
   (focusing-1 ((lex "only") (on {^2 partic affected}) (place adjacent)))))

(def-test focusing-conjunct
  "Ruth opened the letter and only the book."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common)
                       (complex conjunction)
                       (distinct ~(((cat common) (lex "letter"))
                                   ((cat common) (lex "book"))))))))
   (focusing-1 ((lex "only") (on {^2 partic affected distinct ~2}) (place adjacent)))))

(def-test focusing-partitive
  "Ruth opened only two of the letters."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat partitive)
                       (part ((cat cardinal) (value 2)))
                       (part-of ((cat common) (lex "letter") (number plural)))))))
   (focusing-1 ((lex "only") (on {^2 partic affected}) (place adjacent)))))

(def-test focusing-cardinal
  "Ruth opened only two letters."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common)
                       (lex "letter")
                       (cardinal ((value 2)))
                       (definite no)
                       (number plural)))))
   (focusing-1 ((lex "only") (on {^2 partic affected cardinal}) (place adjacent)))))

(def-test focusing-measure
  "Only 3 kilometers were open."
  ((cat clause)
   (tense past)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat measure)
                      (quantity ((value 3) (digit yes)))
                      (unit ((lex "kilometer")))))
            (attribute ((cat ap) (lex "open")))))
   (focusing-1 ((lex "only") (on {^2 partic carrier})))))

(def-test focusing-possessor
  "Only Ruth's letter was open."
  ((cat clause)
   (tense past)
   (proc ((type ascriptive)))
   (partic ((carrier ((cat common)
                      (lex "letter")
                      (possessor ((cat proper)
                                  (animate yes)
                                  (gender feminine)
                                  (lex "Ruth")))))
            (attribute ((cat ap) (lex "open")))))
   (focusing-1 ((lex "only") (on {^2 partic carrier possessor})))))

(def-test focusing-recipient
  "Ruth gave the letter only to Sam."
  ((cat clause)
   (tense past)
   (proc ((type composite) (relation-type possessive) (lex "give")))
   (dative-move no)
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat proper) (animate yes) (gender masculine) (lex "Sam")))
            (possessor {^ affected})
            (possessed ((cat common) (lex "letter")))))
   (focusing-1 ((lex "only") (on {^2 partic affected}) (place adjacent)))))

(def-test focusing-recipient-dative
  "Ruth gave only Sam the letter."
  ((cat clause)
   (tense past)
   (proc ((type composite) (relation-type possessive) (lex "give")))
   (dative-move yes)
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat proper) (animate yes) (gender masculine) (lex "Sam")))
            (possessor {^ affected})
            (possessed ((cat common) (lex "letter")))))
   (focusing-1 ((lex "only") (on {^2 partic affected}) (place adjacent)))))

(def-test focusing-two
  "Ruth also only opened the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "also") (on {^2 proc})))
   (focusing-2 ((lex "only") (on {^2 partic affected})))))

(def-test focusing-two-perfect
  "Ruth has also only opened the letter."
  ((cat clause)
   (tense present-perfect)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "also") (on {^2 proc})))
   (focusing-2 ((lex "only") (on {^2 partic affected})))))

(def-test focusing-two-around-not
  "Ruth just didn't even open the letter."
  ((cat clause)
   (tense past)
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "just") (on {^2 proc}) (under-negation no)))
   (focusing-2 ((lex "even") (on {^2 proc})))))

(def-test focusing-two-before-not
  "Ruth also just didn't open the letter."
  ((cat clause)
   (tense past)
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "also") (on {^2 partic affected})))
   (focusing-2 ((lex "just") (on {^2 proc}) (under-negation no)))))

(def-test focusing-two-subject
  "Only Ruth didn't even open the letter."
  ((cat clause)
   (tense past)
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "only") (on {^2 partic agent})))
   (focusing-2 ((lex "even") (on {^2 proc})))))

(def-test focusing-same-word
  "Only Ruth opened only the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "only") (on {^2 partic agent})))
   (focusing-2 ((lex "only") (on {^2 partic affected})))))

(def-test focusing-into-infinitive
  "She only wants to invite Sam."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "want")))
   (partic ((processor ((cat personal-pronoun)
                        (animate yes)
                        (gender feminine)
                        (index ((concept she)))))
            (phenomenon ((cat clause)
                         (mood to-infinitive)
                         (controlled {^ partic agent})
                         (proc ((type material) (lex "invite")))
                         (partic ((agent ((index {^4 processor index})))
                                  (affected ((cat proper)
                                             (animate yes)
                                             (gender masculine)
                                             (lex "Sam")))))))))
   (focusing-1 ((lex "only") (on {^2 partic phenomenon partic affected})))))

(def-test focusing-into-infinitive-adjacent
  "She wants to invite only Sam."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "want")))
   (partic ((processor ((cat personal-pronoun)
                        (animate yes)
                        (gender feminine)
                        (index ((concept she)))))
            (phenomenon ((cat clause)
                         (mood to-infinitive)
                         (controlled {^ partic agent})
                         (proc ((type material) (lex "invite")))
                         (partic ((agent ((index {^4 processor index})))
                                  (affected ((cat proper)
                                             (animate yes)
                                             (gender masculine)
                                             (lex "Sam")))))
                         (focusing-1 ((lex "only")
                                      (on {^2 partic affected})
                                      (place adjacent)))))))))

(def-test focusing-infinitive-adjacent
  "She wants only to invite Sam."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "want")))
   (partic ((processor ((cat personal-pronoun)
                        (animate yes)
                        (gender feminine)
                        (index ((concept she)))))
            (phenomenon ((cat clause)
                         (mood to-infinitive)
                         (controlled {^ partic agent})
                         (proc ((type material) (lex "invite")))
                         (partic ((agent ((index {^4 processor index})))
                                  (affected ((cat proper)
                                             (animate yes)
                                             (gender masculine)
                                             (lex "Sam")))))))))
   (focusing-1 ((lex "only") (on {^2 partic phenomenon}) (place adjacent)))))

(def-test focusing-infinitive-negative
  "She wants not only to invite Sam."
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "want")))
   (partic ((processor ((cat personal-pronoun)
                        (animate yes)
                        (gender feminine)
                        (index ((concept she)))))
            (phenomenon ((cat clause)
                         (mood to-infinitive)
                         (controlled {^ partic agent})
                         (proc ((type material) (lex "invite")))
                         (partic ((agent ((index {^4 processor index})))
                                  (affected ((cat proper)
                                             (animate yes)
                                             (gender masculine)
                                             (lex "Sam")))))
                         (focusing-1 ((lex "only") (on {^2 partic affected})))
                         (polarity negative)))))))

(def-test focusing-into-clause
  "She only said that Ruth invited Sam."
  ((cat clause)
   (tense past)
   (proc ((type verbal) (lex "say")))
   (partic ((sayer ((cat personal-pronoun)
                    (animate yes)
                    (gender feminine)
                    (index ((concept she)))))
            (verbalization ((cat clause)
                            (mood bound-nominal-declarative)
                            (tense past)
                            (proc ((type material) (lex "invite")))
                            (partic ((agent ((cat proper)
                                             (animate yes)
                                             (gender feminine)
                                             (lex "Ruth")))
                                     (affected ((cat proper)
                                                (animate yes)
                                                (gender masculine)
                                                (lex "Sam")))))))))
   (focusing-1 ((lex "only") (on {^2 partic verbalization partic affected})))))

(def-test focusing-into-clause-subject
  "She said that only Ruth invited Sam."
  ((cat clause)
   (tense past)
   (proc ((type verbal) (lex "say")))
   (partic ((sayer ((cat personal-pronoun)
                    (animate yes)
                    (gender feminine)
                    (index ((concept she)))))
            (verbalization ((cat clause)
                            (mood bound-nominal-declarative)
                            (tense past)
                            (proc ((type material) (lex "invite")))
                            (partic ((agent ((cat proper)
                                             (animate yes)
                                             (gender feminine)
                                             (lex "Ruth")))
                                     (affected ((cat proper)
                                                (animate yes)
                                                (gender masculine)
                                                (lex "Sam")))))))))
   (focusing-1 ((lex "only") (on {^2 partic verbalization partic agent}) (place adjacent)))))

(def-test focusing-clause-adjacent
  "She said only that Ruth invited Sam."
  ((cat clause)
   (tense past)
   (proc ((type verbal) (lex "say")))
   (partic ((sayer ((cat personal-pronoun)
                    (animate yes)
                    (gender feminine)
                    (index ((concept she)))))
            (verbalization ((cat clause)
                            (mood bound-nominal-declarative)
                            (tense past)
                            (proc ((type material) (lex "invite")))
                            (partic ((agent ((cat proper)
                                             (animate yes)
                                             (gender feminine)
                                             (lex "Ruth")))
                                     (affected ((cat proper)
                                                (animate yes)
                                                (gender masculine)
                                                (lex "Sam")))))))))
   (focusing-1 ((lex "only") (on {^2 partic verbalization}) (place adjacent)))))

(def-test focusing-in-two-clauses
  "She only said that Ruth invited only Sam."
  ((cat clause)
   (tense past)
   (proc ((type verbal) (lex "say")))
   (partic ((sayer ((cat personal-pronoun)
                    (animate yes)
                    (gender feminine)
                    (index ((concept she)))))
            (verbalization ((cat clause)
                            (mood bound-nominal-declarative)
                            (tense past)
                            (proc ((type material) (lex "invite")))
                            (partic ((agent ((cat proper)
                                             (animate yes)
                                             (gender feminine)
                                             (lex "Ruth")))
                                     (affected ((cat proper)
                                                (animate yes)
                                                (gender masculine)
                                                (lex "Sam")))))
                            (focusing-1 ((lex "only")
                                         (on {^2 partic affected})
                                         (place adjacent)))))))
   (focusing-1 ((lex "only") (on {^2 partic verbalization})))))

(def-test focusing-ellipsis-subject
  "Ruth opened the letter and only closed the door."
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept ruth)))))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (lex "close")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept ruth)))))
                         (affected ((cat common) (lex "door")))))
                (focusing-1 ((lex "only") (on {^2 proc}))))))))

(def-test focusing-ellipsis-verb
  "Ruth opened the letter and only Sam the door."
  ((cat clause)
   (complex conjunction)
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
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Sam")))
                         (affected ((cat common) (lex "door")))))
                (focusing-1 ((lex "only") (on {^2 partic agent}))))))))

(def-test focusing-no-ellipsis
  "Ruth opened the letter and only Ruth closed the door."
  ((cat clause)
   (complex conjunction)
   (distinct ~(((cat clause)
                (tense past)
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept ruth)))))
                         (affected ((cat common) (lex "letter"))))))
               ((cat clause)
                (tense past)
                (proc ((type material) (lex "close")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender feminine)
                                 (lex "Ruth")
                                 (index ((concept ruth)))))
                         (affected ((cat common) (lex "door")))))
                (focusing-1 ((lex "only") (on {^2 partic agent}))))))))

(def-test focusing-only-in-front
  "Only on Monday did Ruth open the letter."
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (circum ((time ((cat pp)
                   (position front)
                   (prep ((lex "on")))
                   (np ((cat proper) (lex "Monday")))))))
   (focusing-1 ((lex "only") (on {^2 circum time})))))

(def-test focusing-refused-question
  "<fail>"
  ((cat clause)
   (tense past)
   (mood wh)
   (scope {^ partic affected})
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "only") (on {^2 partic affected})))))

(def-test focusing-refused-relative
  "<fail>"
  ((cat common)
   (lex "letter")
   (qualifier ((cat clause)
               (tense past)
               (mood relative)
               (scope {^ partic affected})
               (proc ((type material) (lex "open")))
               (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))))
               (focusing-1 ((lex "only") (on {^2 partic affected})))))))

(def-test focusing-refused-controlled
  "<fail>"
  ((cat clause)
   (tense present)
   (proc ((type mental) (lex "want")))
   (partic ((processor ((cat personal-pronoun)
                        (animate yes)
                        (gender feminine)
                        (index ((concept she)))))
            (phenomenon ((cat clause)
                         (mood to-infinitive)
                         (controlled {^ partic agent})
                         (proc ((type material) (lex "invite")))
                         (partic ((agent ((index {^4 processor index})))
                                  (affected ((cat proper)
                                             (animate yes)
                                             (gender masculine)
                                             (lex "Sam")))))))))
   (focusing-1 ((lex "only") (on {^2 partic phenomenon partic agent})))))

(def-test focusing-refused-agentless
  "<fail>"
  ((cat clause)
   (tense past)
   (focus {^ partic affected})
   (agentless yes)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "only") (on {^2 partic agent})))))

(def-test focusing-refused-same-adverb
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "only") (on {^2 partic affected})))
   (adverb ((lex "only")))))

(def-test focusing-refused-same-np-adverb
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter") (adverb ((lex "only")))))))
   (focusing-1 ((lex "only") (on {^2 partic affected})))))

(def-test focusing-refused-same-addition
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (circum ((addition ((cat adv) (lex "too")))))
   (focusing-1 ((lex "too") (on {^2 partic affected})))))

(def-test focusing-refused-path
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "only") (on {^2 partic affectd})))))

(def-test focusing-refused-no-path
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "only")))))

(def-test focusing-refused-feature
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "only") (on {^2 partic affected}) (plase adjacent)))))

(def-test focusing-refused-medial-subject
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "only") (on {^2 partic agent}) (place medial)))))

(def-test focusing-refused-place
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "too") (on {^2 partic affected}) (place medial)))))

(def-test focusing-refused-two-adjacent
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "only") (on {^2 partic affected}) (place adjacent)))
   (focusing-2 ((lex "just") (on {^2 partic affected}) (place adjacent)))))

(def-test focusing-refused-scope
  "<fail>"
  ((cat clause)
   (tense past)
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "just") (on {^2 partic affected})))
   (focusing-2 ((lex "also") (on {^2 partic affected})))))

(def-test focusing-refused-even-under
  "<fail>"
  ((cat clause)
   (tense past)
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "even") (on {^2 partic affected}) (under-negation yes)))))

(def-test focusing-refused-no-negation
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "only") (on {^2 partic affected}) (under-negation yes)))))

(def-test focusing-refused-question-not
  "<fail>"
  ((cat clause)
   (tense past)
   (polarity negative)
   (mood yes-no)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "just") (on {^2 proc}) (under-negation no)))))

(def-test focusing-refused-adjacent-not
  "<fail>"
  ((cat clause)
   (tense past)
   (polarity negative)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-1 ((lex "just")
                (on {^2 partic affected})
                (under-negation no)
                (place adjacent)))))

(def-test focusing-refused-four
  "<fail>"
  ((cat clause)
   (tense past)
   (proc ((type material) (lex "open")))
   (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (affected ((cat common) (lex "letter")))))
   (focusing-4 ((lex "only") (on {^2 partic affected})))))

(def-test focusing-refused-conjunction
  "<fail>"
  ((cat clause)
   (complex conjunction)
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
                (proc ((type material) (lex "open")))
                (partic ((agent ((cat proper)
                                 (animate yes)
                                 (gender masculine)
                                 (lex "Sam")))
                         (affected ((cat common) (lex "door"))))))))
   (focusing-1 ((lex "too") (on {^2 distinct})))))

;; ============================================================
;; DIRECT SPEECH
;; ============================================================
;; (quoted yes) on an object; (emphatic yes): "!".
;; In a statement (position front) puts it before the subject, and (verb-fronted yes) on the
;; clause puts a verb in the simple present or past before the subject.
;; (cat utterance): utt1, sayer, utt2, for a sentence that the speaker interrupts.

(def-test quoted
  "Ruth said, ``The letter is open.''"
  ((cat clause)
   (tense past)
   (proc ((type verbal) (lex "say")))
   (partic ((sayer ((cat proper) (lex "Ruth")))
            (verbalization ((cat clause)
                            (quoted yes)
                            (proc ((type ascriptive)))
                            (partic ((carrier ((cat common) (lex "letter")))
                                     (attribute ((lex "open")))))))))))

(def-test quoted-question
  "Ruth asked, ``Is the letter open?''"
  ((cat clause)
   (tense past)
   (proc ((type verbal) (lex "ask")))
   (partic ((sayer ((cat proper) (lex "Ruth")))
            (verbalization ((cat clause)
                            (mood yes-no)
                            (quoted yes)
                            (proc ((type ascriptive)))
                            (partic ((carrier ((cat common) (lex "letter")))
                                     (attribute ((lex "open")))))))))))

(def-test quoted-front
  "``The letter is open,'' Ruth said."
  ((cat clause)
   (tense past)
   (proc ((type verbal) (lex "say")))
   (partic ((sayer ((cat proper) (lex "Ruth")))
            (verbalization ((cat clause)
                            (quoted yes)
                            (position front)
                            (proc ((type ascriptive)))
                            (partic ((carrier ((cat common) (lex "letter")))
                                     (attribute ((lex "open")))))))))))

(def-test quoted-front-verb
  "``The letter is open,'' said Ruth."
  ((cat clause)
   (tense past)
   (verb-fronted yes)
   (proc ((type verbal) (lex "say")))
   (partic ((sayer ((cat proper) (lex "Ruth")))
            (verbalization ((cat clause)
                            (quoted yes)
                            (position front)
                            (proc ((type ascriptive)))
                            (partic ((carrier ((cat common) (lex "letter")))
                                     (attribute ((lex "open")))))))))))

(def-test quoted-front-question
  "``Is the letter open?'' asked Ruth."
  ((cat clause)
   (tense past)
   (verb-fronted yes)
   (proc ((type verbal) (lex "ask")))
   (partic ((sayer ((cat proper) (lex "Ruth")))
            (verbalization ((cat clause)
                            (mood yes-no)
                            (quoted yes)
                            (position front)
                            (proc ((type ascriptive)))
                            (partic ((carrier ((cat common) (lex "letter")))
                                     (attribute ((lex "open")))))))))))

(def-test quoted-front-imperative
  "``Open the letter!'' shouted Ruth."
  ((cat clause)
   (tense past)
   (verb-fronted yes)
   (proc ((type verbal) (lex "shout")))
   (partic ((sayer ((cat proper) (lex "Ruth")))
            (verbalization ((cat clause)
                            (mood imperative)
                            (emphatic yes)
                            (quoted yes)
                            (position front)
                            (proc ((type material) (lex "open")))
                            (partic ((affected ((cat common) (lex "letter")))))))))))

(def-test quoted-front-adverb
  "``Yes,'' said Ruth."
  ((cat clause)
   (tense past)
   (verb-fronted yes)
   (proc ((type verbal) (lex "say")))
   (partic ((sayer ((cat proper) (lex "Ruth")))
            (verbalization ((cat adv) (lex "yes") (quoted yes) (position front)))))))

(def-test quoted-front-addressee
  "``The letter is open,'' Ruth told Peter."
  ((cat clause)
   (tense past)
   (proc ((type verbal) (lex "tell")))
   (partic ((sayer ((cat proper) (lex "Ruth")))
            (addressee ((cat proper) (lex "Peter")))
            (verbalization ((cat clause)
                            (quoted yes)
                            (position front)
                            (proc ((type ascriptive)))
                            (partic ((carrier ((cat common) (lex "letter")))
                                     (attribute ((lex "open")))))))))))

(def-test quoted-front-passive
  "``The letter is open,'' Peter was told by Ruth."
  ((cat clause)
   (tense past)
   (proc ((type verbal) (voice passive) (lex "tell")))
   (partic ((sayer ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
            (addressee ((cat proper) (animate yes) (gender masculine) (lex "Peter")))
            (verbalization ((cat clause)
                            (quoted yes)
                            (position front)
                            (proc ((type ascriptive)))
                            (partic ((carrier ((cat common) (lex "letter")))
                                     (attribute ((cat ap) (lex "open")))))))))))

(def-test quoted-front-addressee-pp
  "``The letter is open,'' said Ruth to Peter."
  ((cat clause)
   (tense past)
   (verb-fronted yes)
   (proc ((type verbal) (lex "say")))
   (partic ((sayer ((cat proper) (lex "Ruth")))
            (addressee ((cat pp) (prep ((lex "to"))) (np ((cat proper) (lex "Peter")))))
            (verbalization ((cat clause)
                            (quoted yes)
                            (position front)
                            (proc ((type ascriptive)))
                            (partic ((carrier ((cat common) (lex "letter")))
                                     (attribute ((lex "open")))))))))))

(def-test quoted-front-thought
  "``The letter is open,'' Ruth thought."
  ((cat clause)
   (tense past)
   (proc ((type mental) (lex "think")))
   (partic ((processor ((cat proper) (lex "Ruth")))
            (phenomenon ((cat clause)
                         (quoted yes)
                         (position front)
                         (proc ((type ascriptive)))
                         (partic ((carrier ((cat common) (lex "letter")))
                                  (attribute ((lex "open")))))))))))

(def-test quoted-front-time
  "``The letter is open,'' Ruth said yesterday."
  ((cat clause)
   (tense past)
   (proc ((type verbal) (lex "say")))
   (circum ((time ((cat adv) (lex "yesterday")))))
   (partic ((sayer ((cat proper) (lex "Ruth")))
            (verbalization ((cat clause)
                            (quoted yes)
                            (position front)
                            (proc ((type ascriptive)))
                            (partic ((carrier ((cat common) (lex "letter")))
                                     (attribute ((lex "open")))))))))))

(def-test quoted-front-particle
  "``The letter is open,'' pointed out Ruth."
  ((cat clause)
   (tense past)
   (verb-fronted yes)
   (proc ((type mental) (lex "point") (particle "out")))
   (partic ((processor ((cat proper) (lex "Ruth")))
            (phenomenon ((cat clause)
                         (quoted yes)
                         (position front)
                         (proc ((type ascriptive)))
                         (partic ((carrier ((cat common) (lex "letter")))
                                  (attribute ((lex "open")))))))))))

(def-test quoted-front-future
  "``The letter is open,'' Ruth will say."
  ((cat clause)
   (tense future)
   (verb-fronted yes)
   (proc ((type verbal) (lex "say")))
   (partic ((sayer ((cat proper) (lex "Ruth")))
            (verbalization ((cat clause)
                            (quoted yes)
                            (position front)
                            (proc ((type ascriptive)))
                            (partic ((carrier ((cat common) (lex "letter")))
                                     (attribute ((lex "open")))))))))))

(def-test quoted-front-not
  "``The letter is open,'' Ruth didn't say."
  ((cat clause)
   (tense past)
   (polarity negative)
   (verb-fronted yes)
   (proc ((type verbal) (lex "say")))
   (partic ((sayer ((cat proper) (lex "Ruth")))
            (verbalization ((cat clause)
                            (quoted yes)
                            (position front)
                            (proc ((type ascriptive)))
                            (partic ((carrier ((cat common) (lex "letter")))
                                     (attribute ((lex "open")))))))))))

(def-test quoted-front-asked
  "Did Ruth say, ``The letter is open''?"
  ((cat clause)
   (tense past)
   (mood yes-no)
   (verb-fronted yes)
   (proc ((type verbal) (lex "say")))
   (partic ((sayer ((cat proper) (lex "Ruth")))
            (verbalization ((cat clause)
                            (quoted yes)
                            (position front)
                            (proc ((type ascriptive)))
                            (partic ((carrier ((cat common) (lex "letter")))
                                     (attribute ((lex "open")))))))))))

(def-test utterance-interrupted
  "``The letter,'' said Ruth, ``is open.''"
  ((cat utterance)
   (utt1 ((cat common) (lex "letter")))
   (sayer ((tense past)
           (proc ((type verbal) (lex "say")))
           (partic ((sayer ((cat proper) (lex "Ruth")))))))
   (utt2 ((cat clause)
          (proc ((type ascriptive)))
          (partic ((carrier ((gap yes) (cat common) (lex "letter")))
                   (attribute ((lex "open")))))))))

(def-test utterance-one
  "``I know it,'' said Ruth."
  ((cat utterance)
   (utt1 ((proc ((type mental) (lex "know")))
          (partic ((processor ((cat personal-pronoun) (person first)))))))
   (sayer ((tense past)
           (proc ((type verbal) (lex "say")))
           (partic ((sayer ((cat proper) (lex "Ruth")))))))))

(def-test utterance-two
  "``I know it,'' said Ruth. ``The letter is open.''"
  ((cat utterance)
   (utt1 ((proc ((type mental) (lex "know")))
          (partic ((processor ((cat personal-pronoun) (person first)))))))
   (sayer ((tense past)
           (proc ((type verbal) (lex "say")))
           (partic ((sayer ((cat proper) (lex "Ruth")))))))
   (utt2 ((punctuation ((before ".``") (capitalize yes)))
          (cat clause)
          (proc ((type ascriptive)))
          (partic ((carrier ((cat common) (lex "letter"))) (attribute ((lex "open")))))))))
