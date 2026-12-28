;;; -*- Mode:Lisp; Syntax:Common-Lisp; Package: FUG5 -*-
;;; -----------------------------------------------------------------------
;;; File:         words.lisp
;;; Description:  Tests of the morphology: irregular forms, spelling, a and an
;;; Created:      28 Dec 2026
;;; Package:      FUG5
;;; -----------------------------------------------------------------------

(in-package "FUG5")

(defun word-form (form word)
  "The FORM of WORD, as the linearizer finds it."
  (ecase form
    (past               (morph-verb word nil 'singular 'third 'past))
    (third-person       (morph-verb word nil 'singular 'third 'present))
    (present-participle (morph-verb word 'present-participle 'singular 'third 'present))
    (past-participle    (morph-verb word 'past-participle 'singular 'third 'past))
    (plural             (morph-number word 'plural))
    (comparative        (morph-adj word 'no 'comparative 'positive 'yes))
    (superlative        (morph-adj word 'superlative 'no 'positive 'yes))
    (article            (indefinite-article (list word)))))

;; In each list: a form, then words, each with that form of the word.
(defparameter *word-tests*
  '((past
     "visit" "visited"  "open" "opened"  "develop" "developed"  "plan" "planned"
     "stop" "stopped"  "prefer" "preferred"  "offer" "offered"  "refer" "referred"
     "occur" "occurred"  "control" "controlled"  "travel" "traveled"  "cancel" "canceled"
     "quit" "quit"  "quiz" "quizzed"  "acquit" "acquitted"  "equip" "equipped"
     "star" "starred"  "stir" "stirred"  "fear" "feared"  "clear" "cleared"  "hear" "heard"
     "bar" "barred"  "trek" "trekked"  "look" "looked"  "fix" "fixed"  "play" "played"
     "try" "tried"  "enjoy" "enjoyed"  "bow" "bowed"  "snow" "snowed"  "agree" "agreed"
     "die" "died"  "free" "freed"  "canoe" "canoed"  "panic" "panicked"  "picnic" "picnicked"
     "focus" "focused"  "gas" "gassed"  "kidnap" "kidnapped"  "program" "programmed"
     "format" "formatted"  "benefit" "benefited"  "commit" "committed"  "limit" "limited"
     "submit" "submitted"  "happen" "happened"  "harbor" "harbored"  "listen" "listened"
     "begin" "began"  "run" "ran"  "go" "went"  "undergo" "underwent"  "think" "thought"
     "speak" "spoke"  "wait" "waited"  "need" "needed"  "up" "upped"  "rot" "rotted"
     "rob" "robbed"  "tag" "tagged"  "re-tag" "re-tagged"  "sync" "synced"  "arc" "arced"
     "ski" "skied"  "veto" "vetoed"  "echo" "echoed"  "argue" "argued"  "sue" "sued"
     "box" "boxed"  "buzz" "buzzed"  "wrap" "wrapped"  "unwrap" "unwrapped"
     "gift-wrap" "gift-wrapped"  "tie" "tied"  "crayon" "crayoned"  "riot" "rioted"
     "diet" "dieted"  "fuel" "fueled"  "dial" "dialed"  "kayak" "kayaked"  "shovel" "shoveled"
     "order" "ordered"  "answer" "answered"  "color" "colored"  "wire" "wired"  "help" "helped"
     "start" "started"  "admit" "admitted"  "credit" "credited"  "bus" "bused"
     "worship" "worshipped"  "ticket" "ticketed"  "interpret" "interpreted"  "input" "input"
     "lay" "laid"  "lie" "lied"  "come from" "came from"  "line up" "lined up"
     "look after" "looked after"  "ice skate" "ice skated"  "set out" "set out"
     "put up with" "put up with"  "suffer from" "suffered from"  "slow down" "slowed down"
     "ad lib" "ad libbed")
    (present-participle
     "visit" "visiting"  "open" "opening"  "plan" "planning"  "prefer" "preferring"
     "offer" "offering"  "die" "dying"  "lie" "lying"  "tie" "tying"  "agree" "agreeing"
     "see" "seeing"  "flee" "fleeing"  "dye" "dyeing"  "eye" "eyeing"  "canoe" "canoeing"
     "make" "making"  "argue" "arguing"  "panic" "panicking"  "quit" "quitting"
     "swim" "swimming"  "begin" "beginning"  "run" "running"  "get" "getting"  "hear" "hearing"
     "wear" "wearing"  "control" "controlling"  "travel" "traveling"  "play" "playing"
     "try" "trying"  "ski" "skiing"  "be" "being"  "singe" "singeing"  "age" "aging"
     "bus" "busing"  "up" "upping"  "do" "doing"  "go" "going"  "sit" "sitting"
     "set" "setting"  "cut" "cutting"  "forget" "forgetting"  "upset" "upsetting"
     "beget" "begetting"
     "look up" "looking up"  "take off" "taking off"  "come from" "coming from"
     "underlie" "underlying"  "write" "writing"  "queue" "queuing"  "fix" "fixing"
     "stir" "stirring"  "let" "letting"  "dig" "digging"  "win" "winning")
    (third-person
     "visit" "visits"  "try" "tries"  "play" "plays"  "echo" "echoes"  "go" "goes"  "do" "does"
     "veto" "vetoes"  "quiz" "quizzes"  "fix" "fixes"  "watch" "watches"  "wash" "washes"
     "pass" "passes"  "buzz" "buzzes"  "waltz" "waltzes"  "be" "is"  "have" "has"
     "undergo" "undergoes"  "come from" "comes from"  "line up" "lines up"  "video" "videos"
     "radio" "radios"  "solo" "solos"  "photo" "photos"  "die" "dies"  "run" "runs"
     "look like" "looks like"  "sound like" "sounds like"  "laugh" "laughs")
    (past-participle
     "run" "run"  "come" "come"  "take" "taken"  "write" "written"  "visit" "visited"
     "prefer" "preferred"  "take off" "taken off"  "bear" "borne"  "get" "gotten"
     "swell" "swollen"  "sew" "sewn"  "be" "been"  "do" "done"  "show" "shown"  "hold" "held")
    (plural
     "quiz" "quizzes"  "stomach" "stomachs"  "church" "churches"  "bus" "buses"  "gas" "gases"
     "class" "classes"  "box" "boxes"  "city" "cities"  "day" "days"  "Kennedy" "Kennedys"
     "soliloquy" "soliloquies"  "photo" "photos"  "piano" "pianos"  "hero" "heroes"
     "potato" "potatoes"  "sweet potato" "sweet potatoes"  "logo" "logos"  "euro" "euros"
     "radio" "radios"  "zoo" "zoos"  "NGO" "NGOs"  "MBA" "MBAs"  "1990" "1990s"
     "child" "children"  "grandchild" "grandchildren"  "policeman" "policemen"
     "policewoman" "policewomen"  "businessman" "businessmen"  "human" "humans"
     "German" "Germans"  "shaman" "shamans"  "Newman" "Newmans"  "Englishman" "Englishmen"
     "housewife" "housewives"  "bookshelf" "bookshelves"  "werewolf" "werewolves"
     "jackknife" "jackknives"  "goldfish" "goldfish"  "reindeer" "reindeer"
     "mongoose" "mongooses"  "foot" "feet"  "square foot" "square feet"  "tooth" "teeth"
     "mouse" "mice"  "computer mouse" "computer mice"  "art gallery" "art galleries"
     "school child" "school children"  "mother-in-law" "mothers-in-law"  "analysis" "analyses"
     "crisis" "crises"  "thesis" "theses"  "hypothesis" "hypotheses"  "oasis" "oases"
     "basis" "bases"  "phenomenon" "phenomena"  "criterion" "criteria"  "matrix" "matrices"
     "index" "indexes"  "roof" "roofs"  "belief" "beliefs"  "chief" "chiefs"  "leaf" "leaves"
     "wolf" "wolves"  "half" "halves"  "series" "series"  "species" "species"
     "aircraft" "aircraft"  "person" "people"  "waltz" "waltzes"  "topaz" "topazes"
     "whiz" "whizzes"  "epoch" "epochs"  "monarch" "monarchs"  "patch" "patches"
     "brush" "brushes"  "bath" "baths"  "lens" "lenses"  "campus" "campuses"  "Smith" "Smiths"
     "Jones" "Joneses"  "tomato" "tomatoes"  "video" "videos"  "tax" "taxes"  "hour" "hours"
     "percent" "percent"  "Leaf" "Leafs"  "still life" "still lives"
     "brother-in-law" "brothers-in-law"  "woman" "women"  "ox" "oxen"
     "box office" "box offices"  "World War I" "World War Is"  "business man" "business men")
    (comparative
     "big" "bigger"  "thin" "thinner"  "hot" "hotter"  "tall" "taller"  "solid" "solider"
     "common" "commoner"  "quiet" "quieter"  "happy" "happier"  "gray" "grayer"  "dry" "drier"
     "free" "freer"  "pure" "purer"  "able" "abler"  "clever" "cleverer"  "cruel" "crueler"
     "narrow" "narrower"  "new" "newer"  "bad" "worse"  "good" "better"  "many" "more"
     "much" "more"  "little" "less"  "far" "further"  "old" "older"  "sad" "sadder"
     "red" "redder"  "dull" "duller"  "fit" "fitter"  "slow" "slower"  "few" "fewer"
     "simple" "simpler"  "sweet" "sweeter"  "deep" "deeper")
    (superlative
     "bad" "worst"  "big" "biggest"  "funny" "funniest")))

;; Words that take an, and words that take a
(defparameter *article-tests*
  '(("an"
     "American"  "hour"  "herb"  "hourly"  "honest"  "honorable"  "heir"  "8"  "8th"  "80"
     "800"  "8,000"  "80000"  "11"  "11th"  "11,000"  "11000"  "18"  "18th"  "18,000"  "1800"
     "1845"  "1100-seat"  "18-year-old"  "8-year-old"  "eight"  "eleven"  "eighteen"  "apple"
     "Israeli"  "unusual"  "umbrella"  "urgent"  "uncle"  "usher"  "unimportant"
     "uninteresting"  "unidentified"  "uninvited"  "unanswered"  "unannounced"  "ugly"  "upper"
     "utter"  "urban"  "NBA"  "MBA"  "FBI"  "HTML"  "html"  "XML"  "X-ray"  "x-ray"  "n-gram"
     "nth"  "mp3"  "MP3"  "F-16"  "F16"  "H2O"  "RST"  "NP"  "LLM"  "FD"  "SQL"  "MSc"  "NPs"
     "MIT"  "HIV"  "LED"  "SUV"  "SOS"  "EU"  "FAQ"  "AI"  "ATM"  "IBM"  "e-mail"  "A"
     "A-list"  "O'Brien"  "S-shaped"  "old"  "onerous"  "only"  "ear"  "L"  "honor"  "honoree"
     "under-used"  "un-American"  "Uzbek"  "Urdu"  "hours-long"  "\"8"  "$8"  "$11"  "11.5"
     "8.5"  "MRI"  "SMS"  "RNA"  "NGO"  "LSTM"  "HTTP"  "F.B.I."  "18:30"  "M"  "h-index"
     "unironic"  "uninformed"  "unintended"  "EU-funded"  "umpire"  "I-beam")
    ("a"
     "nurse"  "letter"  "European"  "euphemism"  "euro"  "ewe"  "university"  "unit"  "unique"
     "uniform"  "union"  "unicorn"  "unilateral"  "united"  "universal"  "unigram"
     "unification"  "unifier"  "unidirectional"  "unimodal"  "unanimous"  "unary"  "use"
     "useful"  "user"  "user-friendly"  "usual"  "used"  "utility"  "utopian"  "ubiquitous"
     "uranium"  "urinary"  "Ukrainian"  "UK"  "US"  "USA"  "UN"  "UNESCO"  "UNIX"  "Ugandan"
     "U-turn"  "u-turn"  "UFO"  "UV"  "one"  "one-way"  "One-way"  "once"  "once-great"  "10"
     "100"  "1"  "1,800"  "1,100"  "180"  "110"  "1200"  "7"  "9"  "0.8"  "2"  "17"  "NATO"
     "NASA"  "SURGE"  "FUF"  "RAM"  "LAN"  "FIFA"  "PhD"  "B"  "VP"  "TV"  "PDF"  "pdf"  "CD"
     "T-shirt"  "BBC"  "GPS"  "yellow"  "house"  "historic"  "hotel"  "Honduran"  "Mr."  "Mrs."
     "St."  "McDonald's"  "LaTeX"  "L'Oreal"  "SPARC"  "SNOBOL"  "hobby"  "$10"  "youth"
     "year"  "STEM"  "Roman"  "Mercedes"  "Fiat"  "herd"  "Utah"  "uvula"  "W"  "Kindle")))

(defun test-words ()
  "Checks the forms of *word-tests* and the articles of *article-tests*."
  (let ((total 0) (correct 0))
    (flet ((check (form word expected)
	     (let ((new (word-form form word)))
	       (incf total)
	       (if (equal new expected)
		   (incf correct)
		 (format t "~&~(~s~) of ~s: Expected ~s Instead ~s~%" form word expected new)))))
      (loop for (form . pairs) in *word-tests*
	    do (loop for (word expected) on pairs by #'cddr
		     do (check form word expected)))
      (loop for (article . words) in *article-tests*
	    do (dolist (word words) (check 'article word article))))
    (format t "~&~s words checked - ~s correct.~%" total correct)
    (values)))
