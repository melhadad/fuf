# New features in SURGE 2.4

SURGE 2.4 is dated December 30, 2026. It starts from SURGE 2.2, and has

- corrections of errors of 2.2,
- most of the improvements of SURGE 2.3, the version of Charles Callaway (May 2005, with changes by Yael Netzer).
  They were programmed again for 2.4. The names of the features are mostly those of 2.3,
- a better morphology and linearizer in FUF.

Inputs for SURGE 2.2 can be used as they are, but see [Changed defaults](#changed-defaults). Examples of everything
below are in [inputs/surge24.lisp](../inputs/surge24.lisp), those of
[temporal patterns](#temporal-patterns) in [inputs/tpattern.lisp](../inputs/tpattern.lisp).
[inputs/new-in-24.lisp](../inputs/new-in-24.lisp) has a few examples of each new construction, with what 2.2 did, and
[inputs/fixed-in-24.lisp](../inputs/fixed-in-24.lisp) of each bug of 2.2 that is fixed, with its cause. `(test-words)` in
[inputs/words.lisp](../inputs/words.lisp) checks the morphology.

The ASDF systems are now `surge24` and `surge24-test`. They were `surge22` and `surge22-test`.

**Contents**

- [Changed defaults](#changed-defaults)
- [Morphology and linearizer](#morphology-and-linearizer)
- [Clauses](#clauses)
- [Temporal patterns](#temporal-patterns)
- [Questions and relative clauses](#questions-and-relative-clauses)
- [Tag questions](#tag-questions)
- [Clefts](#clefts)
- [Topicalization](#topicalization)
- [Inversion](#inversion)
- [Prepositional passives](#prepositional-passives)
- [Parentheticals](#parentheticals)
- [Comparative correlation](#comparative-correlation)
- [Raising verbs](#raising-verbs)
- [Phrases](#phrases)
- [Noun phrases](#noun-phrases)
- [Coordination and ellipsis](#coordination-and-ellipsis)
- [Adverbials](#adverbials)
- [Focusing adverbs](#focusing-adverbs)
- [Corrected since 2.2](#corrected-since-22)
- [Not yet in SURGE 2.4](#not-yet-in-surge-24)


## Changed defaults

- **Contractions.** Verbs are contracted: "Ruth doesn't know." "She's tired." "Who's opened it?"
  `(formality formal)` in the input gives the full forms: "Ruth does not know." "Ruth cannot sleep."
  (2.2 had only formal, and "can not" in two words.) More under
  [Morphology and linearizer](#morphology-and-linearizer).
- **The mood of a clause that is a subject or an object**, when neither the clause (`mood`) nor the process
  (`subject-clause`, `object-clause`) says how: "that", if it has a tense or a subject of its own, and an infinitive
  otherwise. "Peter believes that Ruth won." "Peter tried to win."
  (In 2.2 it was always an infinitive, and lost its subject: "Peter believes to win.")
- **No comma before a `co-event` with a binder at the end:** "Ruth opened the letter without reading it", but: "Ruth
  sat in the garden, reading a letter". `(punctuation ((before ",")))` in the `co-event` asks for a comma.
- **The number of joined noun phrases.** With "and" they are plural: "Ruth and Peter are tired."
  With "or", "nor" and "but" the last one decides: "Ruth or the sisters are tired".
  In an apposition, and with "as well as", "rather than" and "but not", it is the first: "Ruth as well as the sisters
  is tired." In 2.2 two noun phrases were singular, and three or more were plural.
  `(number singular)` or `(number plural)` in the conjunction overrides it.
- **Adverbials in a wh-question or a relative clause** stay at the end if they have no position: "Where did Ruth
  sleep on Monday?" In 2.2 the second one went to the front: "On Monday, where did Ruth sleep?"
  In statements and yes-no questions it still does.
- **After a negative adverbial in front** the auxiliary is before the subject: "At no time did Ruth open the letter."
  "Rarely does Ruth sleep." In 2.2: "At no time, Ruth opened the letter." See [Inversion](#inversion).
  Without a position it is at the end, also as the second one: "Ruth sleeps in the garden rarely." In 2.2: "Rarely, Ruth
  sleeps in the garden."
- **A question about a prepositional phrase** has its preposition in front: "On whom did Ruth depend?" "In spite of
  what did Ruth sleep?" In 2.2, the `prep` was lost in most roles: "What did Ruth depend?"
- **"With whom", "for whom" and "against whom" in a relative clause** only if the noun is a person, with
  `(animate yes)` or a gender: "the nurse with whom Ruth slept", "the cat with which Ruth slept". In 2.2 it was always
  "whom".
- **Pronouns agree** with what they refer to (see [Noun phrases](#noun-phrases)).
- **A passive leaves out an agent** that is given only with `(agentless yes)`. When the agent cannot follow "by", as a
  clause with "that", it does not unify. In 2.2 the agent was lost without a word: "Peter was surprised."
- **The passive of a verb with only one participant** does not unify. In 2.2: "Ruth was slept."
- **`focus` on the noun phrase in a prepositional phrase** makes the clause passive, "The letter was looked at by Ruth", or
  it does not unify. In 2.2 it was ignored. See [Prepositional passives](#prepositional-passives).
- **`tpattern` and `aspect` in a clause** are no longer ignored. A pattern that contradicts itself or the `tense`, or that
  no tense can say, does not unify. In 2.2, `(tense past) (tpattern ((:st :before :et)))` gave "Ruth read the letter."
  See [Temporal patterns](#temporal-patterns).
- **`position` in a relater** is no longer ignored, and an unknown one does not unify: `(position end)` gives "Ruth slept,
  however." In 2.2 it was always in front. The same for `(position middle)` in a role of `circum`. See
  [Parentheticals](#parentheticals).
- **A relater in front has a comma on both sides:** "Peter knows that, however, Ruth slept." In 2.2: "Peter knows that
  however, Ruth slept." Only "then" is as before: "Take the hammer and then, hit the nail."
- **`pre-adverb`, `adverb` and the other places in the middle** of a conjunction of clauses do not unify. In 2.2 the words
  were lost. They belong in one of the conjuncts.
- **A question with "ask" or "tell"** has the same order as the statement: "Who asked Peter to open the letter?" "What
  did Peter tell Ruth?" In 2.2: "Who asked to open the letter to Peter?"
  Questions with "give" are as in 2.2, "Who gave the book to Peter?", and `(dative-move yes)` is now possible in them:
  "Who gave Peter the book?"
- **A modal with `(tense past)`** is followed by "have" and the participle: "Ruth must have slept". In 2.2: "Ruth
  must've sleeps".
- **"Not" with a modal of several words** that ends in "to" follows the auxiliary: "Ruth doesn't have to open the letter."
  "Ruth isn't going to open the letter." "Ruth ought not to open the letter." In 2.2: "Ruth has to not open the letter",
  which means that she must not; for that, use "must". As before: "Ruth had better not open the letter."
- **A noun phrase whose determiner cannot say all that the input asks for** does not unify, for example `(total -)`
  with a possessor, "no letter of mine". In 2.2 a part was left out silently: "My letter".
  With `(partitive yes)` as well it is "none of my letters", and for "no letter of mine" see
  [Noun phrases](#noun-phrases). Words that contradict each other, "no few letters", do not unify either.
  `(determiner none)` still leaves out the whole determiner.
- **A noun phrase with a quantifier**, and no number in the input, is plural: "Few letters." In 2.2: "Letter."
- **A conjunction of noun phrases with a possessor, a describer, a classifier, a number or a feature of the determiner**
  does not unify, and neither does a conjunction of prepositional phrases or adjectives with a modifier. In 2.2 these were
  lost without a word. See [Modifiers of a conjunction](#modifiers-of-a-conjunction).
- **A clause with "be" or "become"** whose attribute or carrier cannot be said does not unify, for example with an unknown
  category, or `(polarity -)` in the adjective. Nor does one with a participant of another process, such as `agent`. In 2.2
  all its words were lost: "It is."
- **"There was" and "It rained"** with a participant that they do not have, such as `attribute` in an existential clause, do
  not unify. In 2.2 it was left out without a word. A place is in `circum`: "There was a letter in the garden."
- **A clause without what its verb needs** does not unify: "be" and "become" without `attribute`, `identifier`, `location` or
  `time`, and composite processes such as "make" and "give" without the attribute, the location or what is possessed. In
  2.2: "Ruth is nil." Questions and relative clauses have it in `scope`, "How's Ruth?", and `(verb-phrase-ellipsis yes)`
  leaves it out: "Peter is."
- **An adjective, adverb, noun, phrase, tag or interjection without a word** (`lex`) does not unify, and neither does a
  cardinal or an ordinal without a number, or an empty list. In 2.2: "the nil letter", "Nil, Ruth opened the letter."
- **`(tense past)` in an infinitive or a clause with "-ing"** is said with "have" if the clause around it is not past:
  "Ruth wants to have slept." In 2.2 it was lost: "Ruth wants to sleep." "Ruth wanted to sleep." is as before. A future
  tense there, and `past` or a future in an imperative, do not unify. In 2.2: "Ruth wants will sleep." See
  [Clauses](#clauses).
- **`adverb` in an adjective phrase, an adverb phrase or a prepositional phrase** is said: "very tired", "right in the
  garden". In 2.2 it was lost. See [Phrases](#phrases).
- **`(cat adj)` is one word.** With `modifier`, `adverb`, `(comparative yes)` and other features of a phrase it does not
  unify; use `(cat ap)`. In 2.2 they were lost: "an old nurse". A describer without a category can have them.
- **"How" with another modifier**, "how very tired", does not unify. In 2.2: "How tired is Ruth?"
- **A constituent without a category** no longer becomes "it is". `focusing-adverb` is an adverb by default: "only the
  letter". In 2.2: "it's the letter". What has a `process` but no category in the place of a noun phrase does not unify,
  and neither does an element of a `list` without a category, or a clause with nothing in it but a mood or a tense. In
  2.2: "Ruth knows it.", "the it's red letter", "It is." At the top, a clause still needs no category.
- **A number with `(comparative yes)`** is "two more letters", and does not unify with `(definite yes)`, a possessor or
  another determiner. A number with `superlative`, `evaluative`, or `orientation` alone does not unify. In 2.2 these were
  lost without a word: "two letters".
- **Conjoined clauses:** ellipsis is done in more cases, and no longer where a tense, a polarity or a modal would be
  lost. See [Coordination and ellipsis](#coordination-and-ellipsis).


## Morphology and linearizer

In FUF: [src/lexicon.lisp](../../src/lexicon.lisp), [src/linearize3.lisp](../../src/linearize3.lisp).

- "a" vs "an" depends on how the next word sounds: "an hour", "a university", "an 8", "an NBA team", "an \`\`honest''
  letter". `(a-an an)` or `(a-an a)` on any word overrides it. "a" + "other" gives "another".
- Spelling: "visited" but "preferred", "quizzes", "stomachs", "panicking", "dying", "policemen", "sweet potatoes",
  "came from".
- About 180 more irregular verbs and 90 more irregular plurals.
- Adjectives and adverbs take "-er" or "more" by their form: "taller", "happier", "more beautiful", "more slowly".
  `(inflected yes)` or `(inflected no)` overrides it.
- To add words, or to change what the rules say about a word: `store-verbs`, `store-plurals` and `store-adjs` as
  before, and

  | Call | Result |
  |---|---|
  | `(store-articles '(("historic" "an")))` | "an historic event" |
  | `(store-degrees '(("common" "er")))` | "commoner", not "more common" |
  | `(store-words 'doubles-final '("travel"))` | "travelled", as in British spelling |
  | `(store-words 'oes '("halo"))` | "haloes", not "halos" |

- Contractions: "Ruth didn't open it". "I can't stay". "They'll know".
  - `(formality formal)` in a constituent gives the full forms in all of it, and `(formality informal)` in a part of it
    contracts that part again. `(setq *formality* 'formal)` does it for all inputs of a session.
  - "Must not", "might not" and "shall not" stay, and so does a verb after a noun: "Ruth is tired".
- Negative questions: "Didn't Ruth open the letter?" With `(formality formal)`: "Did not Ruth open the letter?"
- `(end-punctuation "!")` at the top of the FD. `none`: no punctuation.
- `(capitalize title)` at the top of the FD or in `punctuation`: "The House of Cards". Also `every-word`, `all-words`
  and `no`.
- In `punctuation`: quotes and brackets in `before` and `after` are placed correctly; `append-before` and
  `append-after` join a sign to a word ("80F").
- A comma after a dash or an opening quote is left out, and so is a dash before the end of the sentence: "Ruth slept --
  however."
- `moved` and `moved-here`: a constituent with `(moved yes)` is not said in its own place, but where a feature
  `moved-here` leads to it. Clefts use it.
- Cardinals: `(percent yes)`, `(prefix "$")`, `(number-units "million")`, `(format comma)`: "23%", "$8", "five
  million", "12,000".


## Clauses

- `interjection`, `response`, `addressee`: "Oh, yes, Ruth, the letter is open".
  `(position end)` in the addressee: "Open the letter, Ruth". For a place inside the clause see
  [Parentheticals](#parentheticals). They can also be in a conjunction of clauses: "Peter, take the hammer and hit the
  nail."
- `pre-adverb`, `internal-adverb`, `post-adverb` next to `adverb`: "Ruth probably has already carefully opened the
  letter".
- `(particle-position front)` in the process: "Ruth picked up the letter". Before a prepositional phrase the particle is
  in front by default: "Ruth put up with the letter." In 2.2: "Ruth put with the letter up."
- `(reflexive yes)` in the process: "Ruth hurt herself."
- Clauses as `carrier`, `attribute`, `identified` and `identifier`: "The problem is that the letter is open". "Opening
  the letter was a mistake".
- The mood in an object clause is enough: "Peter likes opening letters", with `(mood present-participle)`. (2.2 needed
  `(object-clause present-participle)` in the process too).
- Direct speech: `(quoted yes)` in the verbalization or phenomenon. "Ruth said, \`\`The letter is open.''"
  - With `(position front)` in it, and `(verb-fronted yes)` in the clause: "\`\`The letter is open,'' said Ruth."
  - `(cat utterance)` for "\`\`The letter,'' said Ruth, \`\`is open.''"
- Modals with all 36 tenses: "Ruth must be sleeping". "Ruth must have been sleeping". "Could Ruth have slept?"
- The past without a finite verb:

  | Clause around it | Infinitive | Sentence |
  |---|---|---|
  | `(tense present)` | `(tense past)` | "Ruth wants to have slept." |
  | `(tense present)` | `(tense past-progressive)` | "Ruth wants to have been sleeping." |
  | `(tense past)` | `(tense past)` | "Ruth wanted to sleep." |
  | `(tense past)` | `(tense past-perfect)` | "Ruth wanted to have slept." |

  The same with "-ing": "Ruth likes having slept.", "Ruth slept after opening the letter." In the `complement` of a
  [raising verb](#raising-verbs), `(tense past)` always means that it was earlier: "Ruth seemed to have slept."
- Negation without a finite verb: "Ruth tried not to open the letter". "Not opening the letter, Ruth slept". "Peter
  demanded that Ruth not open the letter".
- A clause after "by": "Peter was surprised by Ruth's opening the letter". "Peter was surprised by what Ruth opened."


## Temporal patterns

`tpattern` says when something happens, and SURGE finds the tense. It is in the clause or in the process, in the place of
`tense`:

```lisp
((cat clause)
 (tpattern ((:et :before :st)))
 (proc ((type material) (lex "read")))
 (partic ((agent ((cat proper) (animate yes) (gender feminine) (lex "Ruth")))
          (affected ((cat common) (lex "letter"))))))
```

"Ruth read the letter." In 2.2 a pattern in the clause was ignored, and most patterns in the process gave a wrong tense.

The times are the speech time `:st`, the event time `:et`, and the reference times `:rt0` to `:rt4`:

| `tpattern` | Sentence |
|---|---|
| `((:et :before :st))` | "Ruth read the letter." |
| `((:et :equals :st))` | "Ruth reads the letter." |
| `((:st :before :et))` | "Ruth will read the letter." |
| `((:st :during :et))` | "Ruth is reading the letter." |
| `((:et :before :rt1) (:rt1 :equals :st))` | "Ruth has read the letter." |
| `((:et :before :rt1) (:rt1 :before :st))` | "Ruth had read the letter." |
| `((:et :before :rt1) (:st :before :rt1))` | "Ruth will have read the letter." |
| `((:st :equals :rt1) (:rt1 :precedes :rt0))` | "Ruth is going to read the letter." |
| `((:rt0 :precedes :st) (:rt0 :during :et))` | "Ruth was reading the letter." |

- **Relations:** `:equals`, `:before`, `:meets`, `:overlaps`, `:during`; `:in` (`:during`, also with a common start or end);
  `:precedes` (`:before`, `:meets` or `:overlaps`); `:includes` (one is in the other, or they are equal); `:any`. They are
  explained in [code/tpat.lisp](../code/tpat.lisp).
- **All 36 tenses** have a pattern of their own. They are the first tests in
  [inputs/tpattern.lisp](../inputs/tpattern.lisp).
- **Several tenses can be right.** SURGE takes the one with the fewest reference times, then the one that adds the
  least to the pattern, then the present.
- **`aspect`** is `event` (the default), `process` or `stative`. A process or a state can go on around its time in a
  simple tense. With `(aspect process)` the last pattern of the table gives "Ruth read the letter." With
  `(aspect stative)`, `((:st :during :et))` gives "Ruth knows the letter", and a progressive tense does not unify.
- **With `tense` as well**, the two must agree.
- **What does not unify:** `((:et :before :st) (:st :before :et))`, also when a contradiction needs several steps; a
  pattern that no tense can say, as the future in an infinitive; and one that is not well-formed: `((:et :sooner :st))`,
  or `(:et :before :st)` with too few parentheses.


## Questions and relative clauses

### Questions with a noun: which, what, whose, how many, how much

They have `(interrogative yes)` in the noun phrase under `scope`. "Which letter did Ruth open?":

```lisp
((cat clause) (mood wh) (tense past) (scope {^ partic affected})
 (proc ((type material) (lex "open")))
 (partic ((agent ((cat proper) (lex "Ruth")))
          (affected ((cat common) (lex "letter") (interrogative yes))))))
```

With one of these in the noun phrase as well:

| Features | Question |
|---|---|
| `(selective no)` | "what letter" |
| `(possessive yes)` | "whose letter" |
| `(quantitative yes)` | "how many letters" |
| `(quantitative yes) (countable no)` | "how much butter" |
| `(orientation -)` | "how few letters", "how little butter" |
| `(quantitative yes) (comparative yes)` | "how many more letters" |
| `(partitive yes) (number plural)` | "which of the letters" |
| `(partitive yes) (quantitative yes)` | "how many of the letters" |

Without `(interrogative yes)` the question is as in 2.2: "What did Ruth open?"

- The noun phrase keeps its other parts: "Which old letter that Peter sent did Ruth open?" "Which two letters did Ruth
  open?" "How many other letters did Ruth open?" "Which of my letters did Ruth open?" "How much of it did Ruth eat?"
- It needs no noun: "Which two did Ruth open?" "How much did Ruth eat?"
- "Which of" is for several things that can be counted. With `(countable no)` or `(number singular)` it does not unify;
  for "butter" there are "which butter" and "how much of the butter".
- A part of the noun phrase can ask: "Which nurse's letter did Ruth open?" "The letter of which nurse did Ruth open?"
  "Which two of my letters did Ruth open?" "Which letter or parcel did Ruth open?"
- The scope is the noun phrase, or the `pp` that it is in: "Which garden did Ruth sleep in?" "In which garden did Ruth
  sleep?" "By which train did she come?" "How many hours did she sleep?"
  With the possessor alone as the scope the clause does not unify.
- They can also be in or from an embedded clause: "Peter knows which letter Ruth opened." "Which letter do you think
  Ruth opened?" "To which nurse do you think Peter sent it?"
  With `(mood wh-ever-nominal)`: "Ruth opened whichever letter Peter sent." "Ruth kept whichever two of my letters he
  opened."

### Other questions

- More than one question in a clause, with the scope on the first: "Which nurse opened which letter?" "Who did what to
  whom when?"
- `(interrogative yes)` in an adjective or adverb under scope: "How tired is Ruth?" "How quickly did Ruth open the
  letter?"
- "With what did Ruth sleep?", with `(animate no)` in the adverbial or in its `np`. "To whom did Ruth run?", with
  `(animate yes)`. In 2.2: "With who did Ruth sleep?" "To where did Ruth run?"
- "Who" also for a conjunction, apposition or partitive with a person in it: "Who opened the letter?", for "Ruth and
  Peter opened the letter."
- The preposition of the input is kept: "Without whom did Ruth sleep?"
- Duration and distance: other adverbials can follow. "For how long did Ruth sleep in the kitchen?"
- The noun phrase under scope can have a `cat` without a noun or a name: "What did Ruth open?", with
  `(affected ((cat common) (animate no)))`.
- `(agentless yes)` and a question about the agent contradict each other.
- With a modal of several words only the auxiliary is before the subject: "Does Ruth have to open the letter?", with
  `(deontic-modality "has to")`. "Isn't Ruth going to open it?" "What did Ruth have to open?" "Had Ruth better sleep?"
  But: "Who has to open the letter?"

### Questions inside a clause

- `(mood wh-nominal)`: "I know who opened the letter."
- `(mood wh-ever-nominal)`: "Peter helps whoever sleeps", "wherever she slept".
- `(mood wh-infinitive)`, the same with an infinitive. It has a scope, and `controlled` says who does it, as in other
  infinitives. "Ruth knows which letter to open.":

  ```lisp
  (phenomenon ((cat clause) (mood wh-infinitive)
               (scope {^ partic affected}) (controlled {^ partic agent})
               (proc ((type material) (lex "open")))
               (partic ((agent ((index {^4 processor index})))
                        (affected ((cat common) (lex "letter")
                                   (interrogative yes)))))))
  ```

  Also "how to open it", "where to sleep", "to which nurse to give the letter", and after a noun, an adjective or a
  preposition: "the question of which letter to open".

### Relative clauses

- The scope of a question or a relative clause can be a partitive, or have a quantifier: "Who opened the letter?", for
  "some of the nurses opened it". "The nurses by whom the letter was opened." "The man some of whose letters Ruth
  opened."
- Relative clauses that start with a whole phrase. The relative pronoun is in the input, inside the phrase under scope.
  "The nurses, one of whom opened the letter.":

  ```lisp
  ((cat common) (lex "nurse") (number plural) (animate yes)
   (qualifier ((cat clause) (mood relative) (restrictive no) (tense past)
               (scope {^ partic agent})
               (proc ((type material) (lex "open")))
               (partic ((agent ((cat partitive)
                                (part ((cat common) (definite no)
                                       (cardinal ((value 1)))))
                                (part-of ((cat relative-pronoun)))))
                        (affected ((cat common) (lex "letter"))))))))
  ```

  It can be the `part-of` of a partitive, the `possessor`, or the noun phrase of a `qualifier`, and all this can be in
  a `pp`: "The letter, the author of which slept." "The nurses, to two of whom Peter gave the letter." "The house, in
  the garden of which Ruth slept."
- Relative clauses on circumstantials: "the garden where Ruth slept", "the day during which Ruth slept", "the way in
  which Ruth slept", "the purpose for which Ruth slept". "Where" and "when" are for "in", "at" and "on". Other
  prepositions stay: "the house near which Ruth slept", "the meeting after which Ruth slept".
- The binder of a clause can be of any category: "the day Ruth arrived".


## Tag questions

With `tag` in a statement or a command ([code/mood.lisp](../code/mood.lisp)):

| Input | Polarity of the tag | Statement | Command |
|---|---|---|---|
| `(tag yes)` | the opposite | "Ruth slept, didn't she?" "Ruth didn't sleep, did she?" | "Open the letter, won't you?" |
| `(tag same)` | the same | "Ruth slept, did she?" | "Open the letter, will you?" |
| `(tag ((lex "right")))` | any words | "Ruth slept, right?" | "Open the letter, okay?", with "okay" |

- The auxiliary follows from the clause ("do" if it has none): "Ruth has slept, hasn't she?" "Ruth has a letter,
  doesn't she?" "Ruth has to sleep, doesn't she?" "Ruth ought to sleep, shouldn't she?" "I'm tired, aren't I?"
- "not" is last if it is not contracted: "Ruth must sleep, must she not?", and with `(formality formal)` "Ruth slept,
  did she not?"
- The pronoun has the number, person and gender of the subject, which the input should give: without them it is "it".
  "They" stands for "everyone", "nobody" and the like, and for a conjunction with "or" or "nor": "Everyone is tired,
  aren't they?" "Ruth or Peter slept, didn't they?" "There was a letter, wasn't there?" "This is a letter, isn't it?"
- Negative is also a clause with "never", "hardly", "rarely" ..., with "no", "none", "nobody", "nothing" in a
  participant, or "few" in the subject: "Nobody slept, did they?" "Ruth has never slept, has she?"
- The tag is after all the adverbials and before an addressee: "Ruth slept, didn't she, Peter?" In a conjunction it is
  in the last conjunct: "Ruth slept and Peter did too, didn't he?" Words in quotes can have one: "\`\`Ruth slept, didn't
  she?'' Peter asked."
- The clause does not unify with a tag in a question, in a subordinate or relative clause, in a conjunct that is not
  the last one or in the conjunction itself, and with `(tag same)` if the clause is negative.


## Clefts

With `cleft` in a clause ([code/cleft.lisp](../code/cleft.lisp)). The rest of the input is that of "Ruth opened the
letter on Monday." without a cleft:

| Input | Sentence |
|---|---|
| `(cleft ((on {^2 partic agent})))` | "It was Ruth who opened the letter on Monday." |
| `(cleft ((on {^2 partic affected})))` | "It was the letter that Ruth opened on Monday." |
| `(cleft ((on {^2 circum time})))` | "It was on Monday that Ruth opened the letter." |
| `(cleft ((on {^2 partic affected}) (type wh)))` | "What Ruth opened on Monday was the letter." |

- `on` leads to a participant, or to a role of `circum` or `pred-modif`, also in a clause inside this one: "It's the
  letter that Ruth wants to open."
- `(mood yes-no)` and `tag` in the clause: "Was it Ruth who opened the letter?" "It was Ruth who opened the letter,
  wasn't it?"
- `polarity` in `cleft`: "It wasn't Ruth who opened the letter." In the clause: "It was Ruth who didn't open the
  letter."
- "It was" if the clause is in the past, otherwise "it is". `tense`, `epistemic-modality` and `deontic-modality` in
  `cleft` change it: "It'll be Ruth who opens the letter." "It must have been Ruth who opened the letter."
- "who" follows a person that is the subject, so a name needs `animate` or a gender. Everywhere else it is "that": "It
  was Ruth that Peter saw."
- "It's me who's tired." With `(formality formal)`: "It is I who am tired."
- The recipient has its preposition: "It was to Sam that Ruth gave the letter." With `(dative-move yes)`: "It was Sam
  that Ruth gave the letter."
- A focusing adverb goes with its phrase: "It was only Ruth who opened the letter." "It was the letter that only Ruth
  opened."
- With `(type wh)` the clause starts with "what", with "when" for `time`, or with "where" for `location`. It is also for
  clauses: "What Ruth wants is to open the letter."
- The clause does not unify if the phrase cannot be moved:
  - with both types: an adjective, the pronoun "it", a part of a noun phrase or of a conjunction, the subject of a
    clause below, an adverbial that is in front, and the adverbials that comment on the whole clause (`result`,
    `concession`, `condition`, `co-event` ... and `reason` with "since");
  - with `it`: a participant that is a clause, but not a present participle: "It was opening the letter that surprised
    Ruth.";
  - with `(type wh)`: a person, a participant with a preposition, and all other roles.
- Nor does it in a command, a question with a question word, a relative clause, an infinitive, or with "there is". In
  a conjunction the cleft is in a conjunct: "It was Ruth who opened the letter and it was Peter who closed the door."


## Topicalization

`topic` in a clause puts a phrase before the subject ([code/topic.lisp](../code/topic.lisp)). "This letter, Ruth
opened.":

```lisp
(partic ((agent ...) (affected ((cat common) (distance near) (lex "letter")))))
(topic ((on {^2 partic affected})))
```

| `on` | Sentence |
|---|---|
| `{^2 partic affected}` | "This letter, Ruth opened on Monday." |
| `{^2 partic attribute}` | "A nurse, Ruth isn't." "Tired, Ruth isn't." |
| `{^2 pred-modif instrument}` | "With this key, Ruth opened the letter." |
| `{^2 partic phenomenon}` | "That Ruth opened this letter, Peter knows." |
| `{^2 partic phenomenon partic affected}` | "The letter, Ruth wants to open." |

- `on` leads to a participant or to a role of `pred-modif`, also in a clause inside this one. For a role of `circum`
  there is `front-adverbial-1`: see [Adverbials](#adverbials).
- There is a comma after the topic, but not with [inversion](#inversion): "Only this letter did Ruth open." It stands next to the subject, after all else that is in front: "However,
  this letter, Ruth opened." The adverbials go to the end if the input does not put them in front: "This letter, Ruth
  opened in the garden on Monday."
- The clause is a statement, a conjunct, or a clause with "that": "Peter knows that this letter, Ruth opened."
- The recipient has its preposition: "To Sam, Ruth gave the letter." With `(dative-move yes)`: "Sam, Ruth gave the
  letter."
- `focus`, `tag` and `verb-phrase-ellipsis` can be in the same clause: "The letter, Sam was given by Ruth." "This
  letter, Ruth opened, didn't she?" "This letter, Ruth didn't."
- A focusing adverb goes with the topic or stays in the clause: "Even this letter, Ruth opened." "This letter, Ruth
  also opened." "This letter, only Ruth opened."
- The clause does not unify
  - if the phrase cannot be moved: the subject, of this clause or of the one it is in; a part of the subject; the
    pronoun "it"; a part of a noun phrase or of a conjunction; a part of words in quotes; the noun phrase after "there
    is";
  - in a question, a command, an infinitive, and all other subordinate clauses;
  - together with `cleft`, or if a clause above moves something out of this one: "What does Peter think that to Sam,
    Ruth gave?"


## Inversion

The verb before the subject in a statement ([code/inversion.lisp](../code/inversion.lisp)).

**After a place**, if the input asks for it with `(inversion yes)` and puts the place in front, with `topic` or with
`front-adverbial-1`. "On the table was a letter.":

```lisp
(inversion yes)
(proc ((type spatial)))
(partic ((located ((cat common) (definite no) (lex "letter")))
         (location ((cat pp) (prep ((lex "on"))) (np ((cat common) (lex "table")))))))
(topic ((on {^2 partic location})))
```

- Also: "In the garden stood a nurse.", with `(front-adverbial-1 {^ circum location})`. "Here comes the nurse." "On the
  table were letters." "On the table must be a letter."
- Only with "be" and with verbs without an object. The clause does not unify with a personal pronoun or a clause as
  subject, in the negative, with `tag` or `verb-phrase-ellipsis`, or without a place in front.

**After a negative phrase or one with "only"** in front, always and without a feature. The auxiliary is before the
subject, "do" if there is none:

| In front | Sentence |
|---|---|
| `topic`, with "only" in `focusing-1` | "Only this letter did Ruth open." |
| `topic` | "Nothing did Ruth open." "To nobody did Ruth give the letter." |
| `(front-adverbial-1 {^ circum time})`, with "only" in `focusing-1` | "Only on Monday did Ruth sleep." |
| `(front-adverbial-1 ((cat adv) (lex "never")))` | "Never has Ruth opened this letter." |
| a role of `circum` with `(position front)` | "At no time did Ruth open the letter." "Rarely does Ruth sleep." |

- A negative adverbial that the input does not put in front goes to the end: "Ruth opened the letter at no time."
- "not" stays after the subject: "Only this letter did Ruth not open."
- `(inversion no)` prevents it after an adverbial: "At no time, Ruth opened the letter." There is none in "With no key,
  Ruth slept.", "For no reason, Ruth slept." and "In no time, Ruth opened the letter.", nor in a command: "Never open
  the letter."
- With a modal of several words only the auxiliary is before the subject: "Never does Ruth have to open the letter."
  "So does Peter." "Only this letter does Ruth not have to open." In the negative "had better" and "would rather" do not
  unify there.

**"So" and "neither"**, as a focusing adverb on the subject, with `(verb-phrase-ellipsis yes)`:

```lisp
(verb-phrase-ellipsis yes)
(focusing-1 ((lex "so") (on {^2 partic agent})))
```

- "Ruth slept and so did Peter." "So is Peter." "So do I." With `(polarity negative)`: "Neither did Peter.", and with
  `(lex "nor")` "Nor did Peter."

For all three:

- The clause is a statement, a conjunct, or a clause with "that": "Peter knows that only this letter did Ruth open."
- There is no comma after the phrase, and it is the last one in front: "However, on the table was a letter." "On Monday,
  only this letter did Ruth open." The other adverbials go to the end if the input does not put them in front.
- A clause that needs inversion and cannot have it does not unify: a question, a clause with "because" or "whether", a
  cleft, a conjunction of clauses as a whole, or a clause out of which something is moved.


## Prepositional passives

The input is the same in both voices: the participant is a `pp`. In the passive its noun phrase is the subject, and the
preposition stays after the verb.

```lisp
((cat clause)
 (tense past)
 (proc ((type lexical)
        (lex "look")
        (voice passive)
        (subcat ((1 {^3 lex-roles looker}) (2 {^3 lex-roles target})))))
 (lex-roles ((looker ((cat proper) (lex "Ruth")))
             (target ((cat pp) (prep ((lex "at"))) (np ((cat common) (lex "letter"))))))))
```

"The letter was looked at by Ruth." Without `(voice passive)`: "Ruth looked at the letter."

`(focus {^ lex-roles target})` makes it passive too, and so does the focus on its `np`. For the second participant
`(voice passive)` is enough. The others are the subject only if `focus` names them:

| The subject is | |
| --- | --- |
| the second participant, in any type of process | "The letter was thought of by Ruth." "Sam was spoken to by Ruth." "This bed was lived in by Ruth." |
| the second of two phrases after the verb | "Sam was talked to about the letter by Ruth." |
| the third participant of a lexical process, with `focus` | "The letter was taken care of by Ruth." (without it: "Care was taken of the letter by Ruth.") |
| a role of `circum` or `pred-modif`, with `focus` | "This bed was slept in by Ruth." |

- With `(agentless yes)`: "The letter was looked at."
- The preposition is right after the verb and its particle: "The letter was put up with by Ruth." "The letter was looked
  at carefully by Ruth."
- `scope`, `cleft`, `controlled` and a focusing adverb can be on the phrase or on its `np`: "What was looked at by Ruth?"
  "The letter that was looked at was open." "It was the letter that was looked at by Ruth." "Sam wants to be looked at."
  "Only the letter was looked at by Ruth."
- Not unified are: an adverbial when the verb has another complement ("This bed was read a letter in"), one that the input
  puts in a place, a conjunction of prepositional phrases, and `focus` on the `np` of a phrase that cannot be the subject.


## Parentheticals

Words between commas inside the clause. A relater has a `position`:

```lisp
((cat clause)
 (tense past)
 (proc ((type material) (effective no) (lex "sleep")))
 (partic ((agent ((cat proper) (lex "Ruth")))))
 (relaters ((time ((cat adv) (lex "however") (position middle))))))
```

| `position` | |
| --- | --- |
| `front` | "However, Ruth slept." |
| `middle` | "Ruth, however, slept." |
| `after-auxiliary` | "Ruth has, however, opened the letter." "Ruth is, however, tired." |
| `end` | "Ruth slept, however." |

`comment` is a new role of `relaters`, next to `time` and `cond`, for what the speaker thinks of it: a word, a phrase or a
clause. It is in the middle by default, and the two others in front: "However, Ruth, of course, slept." In a clause such as
"I think" the object is `none`:

```lisp
(relaters ((comment ((cat clause)
                     (proc ((type mental) (lex "think")))
                     (partic ((processor ((cat personal-pronoun) (person first)))
                              (phenomenon none)))))))
```

"Ruth, I think, slept." In the same way "Ruth, as you know, slept" and "Ruth, it seems, slept".

- `middle` is after the first phrase of the clause: the subject, or what is in front of it. "On Monday, however, Ruth
  slept." "What, however, did Ruth open?" "This letter, however, Ruth opened." "Never, however, has Ruth opened the
  letter." In a cleft it is after the phrase that is moved: "It was Ruth, however, who opened the letter."
- It is after the subject in a yes-no question and in a clause inside another one: "Did Ruth, however, sleep?" "Peter knows
  that Ruth, however, slept." "The nurse who, however, slept." After "there" it is after the auxiliary: "There was, however,
  a letter."
- `after-auxiliary` is after the subject if there is no auxiliary, if it is in front of the subject, and with a modal of
  several words: "Ruth, however, slept." "What did Ruth, however, open?" "Ruth, however, has to open the letter."
- `middle` and `after-auxiliary` are also possible in a role of `circum`, in the interjection and in the addressee: "Ruth, on
  Monday, opened the letter." "Ruth, alas, slept." "This letter, Peter, is open." The interjection can also have
  `(position end)`.
- The commas are the default. `(punctuation ((before "(") (after ")")))` gives "Ruth (however) slept", and `"--"` "Ruth --
  however -- slept".
- An adverb without commas is still in `pre-adverb` or `adverb`: "Ruth probably has already opened the letter."
- Not unified are: two in one place ("Ruth, however, of course, slept"), `middle` in a command, `after-auxiliary` in a
  command without an auxiliary, and both in a conjunction of clauses: there they belong in a conjunct, "Ruth slept and
  Peter, however, didn't sleep."


## Comparative correlation

"The more Ruth sleeps, the happier she is." It is a complex clause with two members, the condition first
([code/correlation.lisp](../code/correlation.lisp)):

```lisp
((cat clause)
 (complex comparative-correlation)
 (distinct ~(((cat clause)
              (proc ((type material) (effective no) (lex "sleep")))
              (partic ((agent ((cat proper) (gender feminine) (lex "Ruth"))))))
             ((cat clause)
              (proc ((type ascriptive)))
              (partic ((carrier ((cat personal-pronoun) (gender feminine)))
                       (attribute ((cat ap) (lex "happy") (comparative yes)))))))))
```

In each member the phrase with `(comparative yes)` goes to the front, after "the":

| Phrase | Sentence |
| --- | --- |
| none | "**The more** Ruth sleeps, the happier she is." |
| adjective | "**The more beautiful** the garden is, the happier Ruth is." |
| with `(polarity negative)` | "The more Ruth sleeps, **the less tired** she is." |
| adverb | "**The more quickly** Ruth opens the letter, the happier Peter is." |
| "little", `(comparative yes)` | "**The less** Ruth sleeps, the more tired she is." |
| noun phrase | "**The more letters** Ruth opens, **the less butter** she eats." |
| in an infinitive | "**The more letters** Ruth wants to open, the happier she is." |

- If there are several, `scope` in the member says which: `(scope {^ partic affected})` gives "The more letters Ruth opens
  more quickly, the happier she is." The phrase can then also be in a clause with "that".
- The noun phrase can have `(definite no)`, `(definite yes)` or neither. With `(partitive yes)`: "The more of the letters Ruth
  opens, the happier she is."
- Each member has its own tense, polarity and modality: "The more Ruth sleeps, the happier she'll be."
- A member can be an adjective or adverb phrase with `(comparative yes)`: "The more, the better." "The sooner Ruth leaves, the
  better."
- A member can be a conjunction: "The more Ruth sleeps and the less she eats, the happier she is."
- The whole is a statement, a conjunct, or a clause with "that": "Peter knows that the more Ruth sleeps, the happier she is."
  What is around it belongs to the whole, not to a member: "However, the more Ruth sleeps, the happier she is."
- The adverbials of a member go to the end: "The more Ruth sleeps on Monday, the happier she is."
- Not unified are:
  - a question, a command, `cleft`, `topic`, `tag`, `inversion` or an adverbial in front in a member;
  - several comparatives without `scope`;
  - a comparative that cannot be in front with "the": with "than", "as happy", "much happier", "two more letters", "a bigger
    garden", "with more letters";
  - a focusing adverb on the comparative, and a conjunction word between the members.


## Raising verbs

`raising` in a clause adds a verb like "seem" ([code/raising.lisp](../code/raising.lisp)). The clause keeps its process
and its participants. "There seemed to be a problem.":

```lisp
((cat clause)
 (tense past)
 (raising ((lex "seem")))
 (proc ((type existential)))
 (partic ((located ((cat common) (definite no) (lex "problem"))))))
```

| `raising` | Sentence |
|---|---|
| `(lex "seem")` | "Ruth seems to sleep." "There seem to be problems." |
| `(lex "turn") (particle "out")` | "There turned out to be a problem." |
| `(lex "say") (voice passive)` | "Ruth is said to sleep." |
| `(cat adj) (lex "likely")` | "There's likely to be a problem." |
| `(cat ap) (lex "likely") (comparative yes)` | "Ruth is more likely to sleep." |

The other features of the clause describe the finite verb, which is the raising verb: "There doesn't seem to be a
problem." "There may seem to be a problem." "Does there seem to be a problem?" "What does Ruth seem to open?" "There
always seems to be a problem." "There seems to be a problem, doesn't there?" What belongs to the second verb is in
`complement`, inside `raising`:

| `complement` | Sentence |
|---|---|
| `(tense past)` | "Ruth seems to have slept." |
| `(tense present-progressive)` | "Ruth seems to be sleeping." |
| `(tense past-progressive)` | "Ruth seems to have been sleeping." |
| `(polarity negative)` | "Ruth seems not to sleep." |
| `(mood present-participle)` | "It stopped raining." "Ruth kept opening the letter." |

- The default `mood` is `to-infinitive`. The input chooses: SURGE does not know that "keep" needs "opening" and not "to
  open".
- `(voice passive)` in the process, and `focus`, are about the second verb: "The letter seems to have been opened by
  Ruth."
- With `(verb-phrase-ellipsis yes)`: "Peter seems to." "Peter is likely to." "So does Peter."
- Focusing adverbs go with the finite verb: "Ruth only seems to sleep.", with `on` leading to `proc` or to `raising`.
- `(epistemic-modality "seems to")` can still be used. It does not agree with the subject, and with `(tense past)` it
  gives "seems to have been".
- The clause does not unify
  - with another feature in `complement`, or another one of `raising`: a modality, a second raising verb, "to me";
  - with a future tense in `complement`, or with a tense next to `present-participle`;
  - with `(verb-phrase-ellipsis yes)` and `present-participle`, except after "so" and "neither";
  - with `verb-fronted`, in a `past-participle` or `verbless` clause, or with a conjunction of verbs in the process;
  - if `raising` is on a conjunction of clauses, and not in its members.


## Phrases

- Adverbs have the same modifiers, comparative, superlative and qualifiers as adjectives: "Ruth ran much faster than
  Peter."
- `adverb`, before everything else: "very tired", "easily the tallest", "also very tired" with a `modifier` too. An
  adverb phrase has it too, "very quickly", and a prepositional phrase, "right in the garden", where it is the same as
  `adverb` in the `prep`.
- Modifiers can be of any category: "three years old". `post-modifier`: "old enough to open the letter".
- Qualifiers of adjectives: also `np`, adverb, `for-to-infinitive` and `wh-nominal`.
- The object of a preposition: also a clause, an adverb or a `pp`: "without opening the letter", "until recently",
  "from under the table".


## Noun phrases

### Names, nouns and their parts

- Names can have a `describer`, `classifier`, `qualifier`, `possessor`, `distance`, `status`, `ordinal` and `cardinal`,
  `(definite no)` and `(determiner none)`: "the famous Shannon Hotel in Ireland", "a second Ruth".
  A relative clause after a name is not restrictive by default: "Ruth, who opened the letter, is tired."
- `adverb`, before everything else: "only Ruth", "almost all the letters". See also
  [Focusing adverbs](#focusing-adverbs). With a `pp` it can also be in the `prep`, as in 2.2: "only in Paris".
- Qualifiers: also `np`, adverb, and clauses with "that", "when", "who": "five dollars a share", "the room upstairs",
  "the fact that Ruth slept".
- Possessors: also date, measure and partitive; the "'s" is at the end of the phrase: "the king of England's car",
  "three days' work". Not after a comma, "Ruth, who's tired,'s sister", which does not unify: "the sister of Ruth, who's
  tired".
- Classifiers: also date, `cardinal` and `absolute-time`: "a 5 p.m. meeting".
- `(status "other")` and a number: "the other two letters", but "two other letters" with `(definite no)`. An ordinal
  and a number: "the second two letters".
- A number and `(comparative yes)`: "two more letters", "at least two more letters", and with `(orientation -)` "two fewer
  letters". It is indefinite.
- `(total +) (number singular)` is "each letter"; "every letter" with `(reference-type collective)` or an adverb:
  "almost every letter", "not every letter".
- Dates: `modifier`, `qualifier` and cardinal days: "early June", "June 13, 1999".
- `(cat absolute-time)` with `hour`, `minute`, `period`: "5:05 p.m."

### Some of them, none of my letters

- `(partitive yes)` and a quantifier keep the possessor or distance after "of": "Most of my letters." "A few of these
  letters." "Some of Ruth's butter." "All of it."
  With `(definite no)`: "A small number of letters." "A small amount of butter."
- `(partitive yes)` with `(total -)`: "None of my letters." "None of it."
  With `(reference-number dual)` as well: "Neither of them."
- `(partitive yes)` with `(selective yes)`: "Some of the letters", "any of them" with `(reference-polarity -)`, and
  "either of my letters" with `(reference-number dual)`.
- `(partitive yes)` with `(number singular)` is about a part of one thing: "Most of the letter." "All of my letter."
- In a `(cat partitive)`, `part-of` can be a pronoun or a name: "One of them is open." "The rest of us." "Two of
  these." "Half of Paris." An adverb goes before it: "Only two of the letters are open."
- `(total -) (comparative yes)`: "No more letters." "No less butter."

### Without a noun: mine, none

- Noun phrases without a noun, with `(head ((gap yes)))`: "Ruth opened mine", with a pronoun as possessor. "Hers is
  open." "Ruth opened none", with `(total -)`.
- "No letter of mine", with such a noun phrase in the qualifier:

  ```lisp
  ((cat common) (lex "letter") (total -)
   (qualifier ((cat pp) (prep ((lex "of")))
               (np ((cat common) (head ((gap yes)))
                    (possessor ((cat personal-pronoun) (person first))))))))
  ```

### Pronouns

- Pronouns that share their `index` with a conjunction, an apposition, a partitive or a measure: "Ruth and Peter opened
  their letter." "Ruth, my sister, opened her letter." "Ruth or Peter opened his letter." "Two of the nurses opened
  their letter." "Ruth and I opened our letter." "Ruth and Peter washed themselves." In 2.2 they were "it", "its" and
  "itself".
- Their own number, person and gender come first: "The team opened the letter because they were tired." "The ship lost
  her crew." An index path that leads to a role the clause does not have is not used.
- `(gender neuter)` in a pronoun gives "it", also with `(animate yes)`: "The dog hurt its leg."


## Coordination and ellipsis

- `pre-conj`: "both Ruth and Peter", "either Ruth or Peter".
- `(joint yes)` in a complex possessor: "Ruth and Peter's car".
- Adverbs, dates, measures, partitives and addresses can be conjoined.
- Questions: "Did Ruth open the letter and close the door?" "What did Ruth open and what did Peter close?" "Does Ruth
  have to open the letter and close the door?" Another verb in front is said: "Must Ruth open the letter and does she
  close the door?"

### Modifiers of a conjunction

A conjunction of noun phrases can have a `qualifier`, which is after the last member:

```lisp
((cat common)
 (complex conjunction)
 (distinct ~(((cat proper) (animate yes) (gender feminine) (lex "Ruth"))
             ((cat proper) (animate yes) (gender masculine) (lex "Peter"))))
 (qualifier ((cat clause)
             (mood relative)
             (scope {^ partic carrier})
             (proc ((type ascriptive)))
             (partic ((carrier ((cat common) (animate yes)))
                      (attribute ((cat ap) (lex "tired"))))))))
```

"Ruth and Peter, who are tired."

- It is the same as in a single noun phrase: "The king and the queen of England." "The king and the queen who opened the
  letter." "The king and the queen, helped by Ruth." `restrictive` also does the same: after nouns there is no comma by
  default, after a conjunction of only names a clause has commas.
- "Who" if all members are persons: names of persons, `(animate yes)`, or a gender. Otherwise "which" or "that": "Ruth and
  her letter, which were in the garden". `animate` in the conjunction overrides it.
- The verb of the clause agrees as the main verb does: "Ruth and Peter, who are tired", "Ruth or Peter, who's tired", "Sam
  and I, who are tired".
- Also in an apposition: "Ruth, my sister, who's tired, slept."
- A `qualifier` in the last member belongs to that one only: "Ruth and Peter, who's tired, slept."
- All other modifiers belong in the members. For both at once, conjoin the nouns in the `head`: "my old king and queen", with
  the possessor and the describer in the noun phrase. One of these nouns can have a `describer` or a `classifier` of its own:
  "the king and old queen".

### Ellipsis in conjoined clauses

It is done at every level and for any number of clauses:

| Left out | Example |
|---|---|
| the same verb | "Ruth opened the letter and Peter the door." |
| the same subject | "Ruth opened the letter, closed the door and slept." |
| both | "Ruth opened the letter and the door." |

- The verb is said if its tense, polarity, modality, voice or adverb is not the same: "Ruth opened the letter and Peter
  didn't open the door."
- Subjects are the same if they share their `index`, or have the same `concept` in it. But a pronoun after a noun is
  said: "Ruth opened the letter and she closed the door."
- With three or more clauses it is all or none: a verb (or a subject) is left out in all clauses after the first, or in
  none.
- `(verbal-ellipsis no)` and `(subject-ellipsis no)` in the conjunction: say all.

### Verb phrase ellipsis: Peter did too

`(verb-phrase-ellipsis yes)` in a clause, conjoined or not. The input keeps its process and its participants, and only
what stands for them is said. It is never done if the input does not ask for it.

- "Ruth opened the letter and Peter did too." "Ruth can, but Peter can't." "Ruth is tired and Peter is too."
- "The letter was opened by Ruth and the parcel was too." "Peter doesn't want to." "Peter knows that Ruth did."
- "Who did?" "Didn't Peter?" "Don't."

| Said | Not said |
|---|---|
| the subject | the verb |
| the auxiliaries ("do" if there is none) | its complements (also "by Ruth") |
| "to" in an infinitive | the particle |
| the main verb "be" | `internal-adverb`, `post-adverb` |
| the other adverbs, and `circum`: "Peter did on Monday." | `pred-modif`: what is new must be in `circum` |

- An adverb is before the auxiliary in a positive clause, and after "not" in a negative one: "Peter never did." "Peter
  didn't always."
- "too" is a focusing adverb on the subject: `(focusing-1 ((lex "too") (on {^2 partic agent})))`. It becomes "either"
  in a negative clause: "Peter didn't either."
- The clause does not unify if nothing can stand for the verb (in a participle, a `bare-infinitive`, a clause without a
  verb, or with `verb-fronted`), or if a focusing adverb is on something that is not said.


## Adverbials

### The order

A path in the clause puts a role of `circum` in a place. "Ruth slept yesterday in the kitchen.":

```lisp
(circum ((time ...) (location ...)))
(end-adverbial-1 {^ circum time})
(end-adverbial-2 {^ circum location})
```

| Where | Places |
|---|---|
| in front | `front-adverbial-1`, `front-adverbial-2` |
| in the middle | `pre-adverb`, `adverb`, `internal-adverb`, `post-adverb`, and `mid-adverbial`, which is new, before the object: "Peter told Ruth yesterday that Bo left." |
| at the end | `end-adverbial-1` ... `end-adverbial-5`, `final-adverbial` |

- The roles without a place take the places that are free, in the same way as before: with only
  `(end-adverbial-1 {^ circum time})` the location goes to the front, "In the kitchen, Ruth slept yesterday."
  `(position front)` and `(position end)` in a role still ask for one side of the clause.
- A role has one place. A clause that has it in two does not unify, for example with
  `(front-adverbial-1 {^ circum time})` and `(end-adverbial-1 {^ circum time})`. In 2.2 every role with a place was
  said again: "On Monday Ruth slept on Monday."
- Only the roles of `circum` can be put in a place. With a path to anything else the clause does not unify: a
  participant, a role of `pred-modif`, a relater (it has a [position](#parentheticals)), a part of a role, or a role of another
  clause. As in 2.2, a place can
  also have a constituent of its own: `(end-adverbial-1 ((cat adv) (lex "home")))`.
- A conjunction of clauses has the places in front and at the end.

### The roles

- `time2` and `location2`: "Ruth slept on Monday at noon."
- More categories: "this way", "smiling" (`manner`); "like a bird" (`comparison`); "with her back to the door"
  (`co-event`); "too" (`addition`); "far" (`distance`); "by the noon train" (`means`); "only to lose it" (`result`).
- `origin` is also a role of `circum`: "Ruth called Peter from Paris." 2.2 left it out without a word.


## Focusing adverbs

`focusing-1`, `focusing-2` and `focusing-3` in a clause: "only", "just", "even", "also", "too", "alone" and others
([code/focusing.lisp](../code/focusing.lisp)). The input says what the adverb focuses on, and the grammar where it
stands. "Ruth only opened the letter.":

```lisp
(partic ((agent ...) (affected ((cat common) (lex "letter")))))
(focusing-1 ((lex "only") (on {^2 partic affected})))
```

With `(focus {^ partic affected})`, which makes it passive: "Only the letter was opened by Ruth."

- **`on`** is a path to a constituent of the clause or of a clause below it, which must be said. `{^2 proc}` is the verb
  with all that follows it. "She only wants to invite Sam", with
  `(on {^2 partic phenomenon partic affected})`.
- **The numbers** are the scope, widest first: "Ruth just didn't even open the letter." "Only Ruth opened only the
  letter."
- **`under-negation`** is `yes` or `no`: with `(under-negation yes)` "Ruth didn't just open the letter.", with `no`
  "Ruth just didn't open the letter." Without it: `yes` for "only" and "just", `no` for "also" and "too", and for all
  if the focus is the subject. "Even" stands after "not", but is never under it: "Ruth didn't even open the letter."
- **`place`** is `medial`, `adjacent` or `final`:

  | `place` | Example |
  |---|---|
  | `medial` | "Ruth only opened the letter on Monday." |
  | `adjacent` | "Ruth opened the letter only on Monday." |
  | `final` | "Ruth opened the letter on Monday too." |

  Without it:

  | Adverb | Place |
  |---|---|
  | "only", "just", "even", all others | adjacent to the subject, else medial |
  | "also", "likewise", "similarly" | medial |
  | "too", "as well" | final; "either" in a negative clause |
  | "alone", "for instance" | adjacent, after the focus |
  | "especially" | medial, but adjacent to the subject and to a role of `circum` |

  If the medial place cannot be used, the adverb stands next to its focus.
- Before a preposition: "only on Monday", "only to Sam". Before the whole noun phrase if the focus is a part of it,
  such as the describer.
- The other slots stay as they are: `(adverb ((lex "only")))` in the clause does not say what is in focus. "Ruth has
  never even opened the letter", with "never" as `adverb`.

A clause does not unify if an adverb cannot be said as the input asks:

- `on` is missing, or leads to nothing or to something that is not said: "What did Ruth only open?", with "only" on
  "what"
- the place is not possible: "only" with `(place medial)` on the subject
- the same word is in a slot of the clause or of the focus as well
- an adverb with `(under-negation no)` comes after one with `yes`
- `under-negation` cannot be said as it is given: with `(under-negation no)`, "just" cannot be in "Didn't Ruth open the
  letter?"
- "only" is on an adverbial in front of a clause that cannot have [inversion](#inversion), such as a question
- the clause is a conjunction: put the adverb in the conjuncts.


## Corrected since 2.2

- "20 points were scored." "Two of the nurses are tired."
- "Utah Jazz has won."
- "The last two letters." "Twice the price."
- "Peter told Ruth a story." "Peter said a word to Ruth." "To whom did Peter tell a story?" (`addressee` and
  `verbalization`)
- "Has Ruth already opened the letter?" "Ruth is always tired."
- "Does Ruth have to open the letter?" "Is Ruth going to open the letter?" In 2.2: "Has to Ruth open the letter?"
- "What did Ruth become?" "For whom did Ruth open the letter?"
- "Peter hurt himself." "Her opening the letter surprised Peter."
- "Ruth, my sister, opened the letter."
- "Peter knows that Ruth opened the letter and that Bo read it."
- "The letter was opened by Ruth because she was tired." In 2.2 the agent was lost when a pronoun shared its index.
- "What was opened?" "The letter that was opened." "Who was given the book by Ruth?" "Ruth was told by Peter that Dan
  slept."
- "Who's tired?", for "I'm tired." "Who hurt himself?" "By whom was the letter opened?" "I, Ruth, am tired."
- "The team opened the letter for them." In 2.2: "for they".
- "Don't be sad."
- "All of these letters." "Few of them." In 2.2: "All of this letters." "Few of the them."
- "Peter sent the letter to two of my nurses." "Peter sent the letter to the two nurses." In 2.2: "to 2 to my nurses",
  "to the 2 nurses".
- "Who opened the letter?" "The letters that Ruth opened." In 2.2, with `(partitive yes)` in the scope: "Whom opened the
  letter?" "The letters the that Ruth opened."
- "To whom do you think Ruth sent the letter?", also with `(dative-move no)`. In 2.2 the unification did not end.
- "Ruth came by the two trains." "Ruth came by this train." In 2.2: "by trains", "by train".
- "I, who am tired, slept." In 2.2 the unification did not end.
- "The king and old queen slept." In 2.2 the describer was lost.
- "However, Ruth slept in the kitchen on Monday." In 2.2 a relater with two adverbials did not unify.
- "Tomorrow, take the hammer and hit the nail." In 2.2 a conjunction of imperatives lost its adverbials without a word.
- "The nurse who waited, in spite of the noise, opened the letter." In 2.2 the second comma was missing.
- "Ruth read the letter", for `(tpattern ((:et :before :st)))`. In 2.2: "Ruth reads the letter." See
  [Temporal patterns](#temporal-patterns).
- FUF: after backtracking, a feature that is reached through a chain of paths could keep the value of the branch that
  failed.


## Not yet in SURGE 2.4

- The order of the roles of `pred-modif`: always "this way home".
  Workaround: constituents in the places themselves, as in `place-c5` in
  [inputs/surge24.lisp](../inputs/surge24.lisp): "Bo often runs home this way now."
- "This letter, Ruth opened it."
- "Had Ruth opened the letter, Peter would have slept."
- "Ruth is happier the more she sleeps." Workaround: "She's happier as Ruth sleeps more."
- "The stronger the wind, the higher the waves.", without "be".
- "There seems to me to be a problem." "There seems to be likely to be a problem."
- "They met each other." Workaround: `(cat quantified-pronoun) (lex "each other")`.
- Two adverbials with the same role, other than time and location: "with care in silence". Workaround: constituents in the
  places themselves, as above.
- "These king and queen are tired", with `(distance near)`, `(number plural)` and two nouns in the `head`. Workaround for
  "this king and queen": a conjunction of noun phrases, the second with `(determiner none)`.
- A raising verb with a very long subject and an adverbial at the end can run out of backtracking: "The bear, which bites
  people and whose claws are sharp, seems to be big in Paris." Workaround: the adverbial in front.
- The participant under scope must be in `partic`, if only as `((cat common))`.
- A focusing adverb next to a date or an address.
  Workaround: put it in the `prep`, or in a place that is not adjacent.
