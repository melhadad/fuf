;;; -*- Mode:Lisp; Syntax:Common-Lisp; Package:FUG5 -*-
;;; -----------------------------------------------------------------------
;;; File:         LEXICON.L
;;; Description:  Lexicon for FUG5
;;; Author:       Jay Meyer
;;; Created:      16-Mar-87
;;; Modified:     01-Jul-88 (Michael Elhadad)
;;;               30 Apr 90 - moved exports from here to fug5
;;;               28 Dec 26 - about 180 more irregular verbs and 90 more plurals;
;;;                           bad, little, many, much...; run/ran/run.
;;;                         - lists for a/an, for doubled consonants, for -oes,
;;;                           for compounds and for verbs with a particle.
;;;                         - lists for -er or more, for contractions and for
;;;                           the small words of titles.
;;; Package:      FUG5
;;; Status:       Experimental
;;; -----------------------------------------------------------------------
;;;
;;; FUF - a functional unification-based text generation system. (Ver. 5.4)
;;;
;;; Copyright (c) 1987-2027 by Michael Elhadad.
;;;
;;; Released under the MIT License. See the file LICENSE.
;;; -----------------------------------------------------------------------

(in-package "FUG5")
(format t "Lexicon...~%")

;; -----------------------------------------------------------------------
;; Lexicon - JMyers comments as of 3/16/87
;; The lexicon contains only irregular plurals and irregular verb conjugations
;; [and pronouns - experimental]. It is accessed during the process of
;; linearization.  Entries are represented as strings to control capitalization
;; and to allow the use of phrases.  There is no particular rationale for the
;; entries listed here and the lexicon should be extended as needed.
;; -----------------------------------------------------------------------


;; ------------------------------------------------------------
;; GLOBAL VARIABLES
;; ------------------------------------------------------------


(setq *irreg-plurals*
      ;; (key plural)
      ;; some pronouns are included to prevent pluralization
      '(("addendum" "addenda")
	("aircraft" "aircraft")
	("alga" "algae")
	("alumna" "alumnae")
	("alumnus" "alumni")
	("analysis" "analyses")
	("appendix" "appendices")
	("automaton" "automata")
	("bacterium" "bacteria")
	("barracks" "barracks")
	("bison" "bison")
	("brother-in-law" "brothers-in-law")
	("cactus" "cacti")
	("caiman" "caimans")
	("calf" "calves")
	("chassis" "chassis")
	("child" "children")
	("Chinese" "Chinese")
	("clothes" "clothes")
	("codex" "codices")
	("corps" "corps")
	("corpus" "corpora")
	("criterion" "criteria")
	("crossroads" "crossroads")
	("curriculum" "curricula")
	("data" "data")
	("datum" "data")
	("daughter-in-law" "daughters-in-law")
	("deer" "deer")
	("die" "dice")
	("Dutchman" "Dutchmen")
	("elf" "elves")
	("Englishman" "Englishmen")
	("epoch" "epochs")
	("erratum" "errata")
	("eunuch" "eunuchs")
	("father-in-law" "fathers-in-law")
	("fish" "fish")
	("foot" "feet")
	("Frenchman" "Frenchmen")
	("fungus" "fungi")
	("gallows" "gallows")
	("genus" "genera")
	("glasses" "glasses")
	("goods" "goods")
	("goose" "geese")
	("half" "halves")
	("headquarters" "headquarters")
	("hoof" "hooves")
	("human" "humans")
	("Irishman" "Irishmen")
	("Japanese" "Japanese")
	("knife" "knives")
	("larva" "larvae")
	("leaf" "leaves")
	("life" "lives")
	("loaf" "loaves")
	("man" "men")
	("many" "many")
	("matriarch" "matriarchs")
	("matrix" "matrices")
	("means" "means")
	("memorandum" "memoranda")
	("monarch" "monarchs")
	("moose" "moose")
	("mother-in-law" "mothers-in-law")
	("mouse" "mice")
	("nonhuman" "nonhumans")
	("nucleus" "nuclei")
	("oats" "oats")
	("offspring" "offspring")
	("ottoman" "ottomans")
	("ox" "oxen")
	("pants" "pants")
	("passer-by" "passers-by")
	("passerby" "passersby")
	("patriarch" "patriarchs")
	("percent" "percent")
	("person" "people")
	("phenomenon" "phenomena")
	("pliers" "pliers")
	("Portuguese" "Portuguese")
	("radius" "radii")
	("runner-up" "runners-up")
	("salmon" "salmon")
	("scarf" "scarves")
	("scissors" "scissors")
	("Scotsman" "Scotsmen")
	("self" "selves")
	("series" "series")
	("shaman" "shamans")
	("sheaf" "sheaves")
	("sheep" "sheep")
	("shelf" "shelves")
	("sister-in-law" "sisters-in-law")
	("some" "some")
	("son-in-law" "sons-in-law")
	("spacecraft" "spacecraft")
	("species" "species")
	("stimulus" "stimuli")
	("stomach" "stomachs")
	("stratum" "strata")
	("superhuman" "superhumans")
	("swine" "swine")
	("Swiss" "Swiss")
	("syllabus" "syllabi")
	("talisman" "talismans")
	("thanks" "thanks")
	("that" "that")
	("them" "them")
	("there" "there")
	("these" "these")
	("they" "they")
	("thief" "thieves")
	("those" "those")
	("tongs" "tongs")
	("tooth" "teeth")
	("trousers" "trousers")
	("trout" "trout")
	("vertebra" "vertebrae")
	("vertex" "vertices")
	("Vietnamese" "Vietnamese")
	("walkman" "walkmans")
	("Welshman" "Welshmen")
	("wharf" "wharves")
	("which" "which")
	("wife" "wives")
	("wolf" "wolves")
	("woman" "women")))

;; (sort *irreg-plurals* #'string-lessp :key #'car)

;; The irregular conjugation of "to be" is handled by a function
;; in the linearizer (morph-be).

(setq *irreg-verbs*
      ;; (root present-third-person-singular past present-participle past-participle)
      ;; American forms, where there is a choice: gotten, spilled.
      ;; "lie" is regular here (lied); "lie, lay, lain" must be stored if it is wanted.
      '(("arise" "arises" "arose" "arising" "arisen")
	("awake" "awakes" "awoke" "awaking" "awoken")
	("bear" "bears" "bore" "bearing" "borne")
	("beat" "beats" "beat" "beating" "beaten")
	("become" "becomes" "became" "becoming" "become")
	("befall" "befalls" "befell" "befalling" "befallen")
	("beget" "begets" "begot" "begetting" "begotten")
	("begin" "begins" "began" "beginning" "begun")
	("behold" "beholds" "beheld" "beholding" "beheld")
	("bend" "bends" "bent" "bending" "bent")
	("beset" "besets" "beset" "besetting" "beset")
	("bet" "bets" "bet" "betting" "bet")
	("bid" "bids" "bid" "bidding" "bid")
	("bind" "binds" "bound" "binding" "bound")
	("bite" "bites" "bit" "biting" "bitten")
	("bleed" "bleeds" "bled" "bleeding" "bled")
	("blow" "blows" "blew" "blowing" "blown")
	("break" "breaks" "broke" "breaking" "broken")
	("breastfeed" "breastfeeds" "breastfed" "breastfeeding" "breastfed")
	("breed" "breeds" "bred" "breeding" "bred")
	("bring" "brings" "brought" "bringing" "brought")
	("broadcast" "broadcasts" "broadcast" "broadcasting" "broadcast")
	("build" "builds" "built" "building" "built")
	("burst" "bursts" "burst" "bursting" "burst")
	("bus" "buses" "bused" "busing" "bused")
	("buy" "buys" "bought" "buying" "bought")
	("cast" "casts" "cast" "casting" "cast")
	("catch" "catches" "caught" "catching" "caught")
	("choose" "chooses" "chose" "choosing" "chosen")
	("cling" "clings" "clung" "clinging" "clung")
	("come" "comes" "came" "coming" "come")
	("cost" "costs" "cost" "costing" "cost")
	("creep" "creeps" "crept" "creeping" "crept")
	("cut" "cuts" "cut" "cutting" "cut")
	("deal" "deals" "dealt" "dealing" "dealt")
	("dig" "digs" "dug" "digging" "dug")
	("do" "does" "did" "doing" "done")
	("draw" "draws" "drew" "drawing" "drawn")
	("drink" "drinks" "drank" "drinking" "drunk")
	("drive" "drives" "drove" "driving" "driven")
	("eat" "eats" "ate" "eating" "eaten")
	("fall" "falls" "fell" "falling" "fallen")
	("feed" "feeds" "fed" "feeding" "fed")
	("feel" "feels" "felt" "feeling" "felt")
	("fight" "fights" "fought" "fighting" "fought")
	("find" "finds" "found" "finding" "found")
	("flee" "flees" "fled" "fleeing" "fled")
	("fling" "flings" "flung" "flinging" "flung")
	("fly" "flies" "flew" "flying" "flown")
	("forbid" "forbids" "forbade" "forbidding" "forbidden")
	("forecast" "forecasts" "forecast" "forecasting" "forecast")
	("forego" "foregoes" "forewent" "foregoing" "foregone")
	("foresee" "foresees" "foresaw" "foreseeing" "foreseen")
	("foretell" "foretells" "foretold" "foretelling" "foretold")
	("forget" "forgets" "forgot" "forgetting" "forgotten")
	("forgive" "forgives" "forgave" "forgiving" "forgiven")
	("forgo" "forgoes" "forwent" "forgoing" "forgone")
	("forsake" "forsakes" "forsook" "forsaking" "forsaken")
	("freeze" "freezes" "froze" "freezing" "frozen")
	("get" "gets" "got" "getting" "gotten")
	("give" "gives" "gave" "giving" "given")
	("go" "goes" "went" "going" "gone")
	("grind" "grinds" "ground" "grinding" "ground")
	("grow" "grows" "grew" "growing" "grown")
	("hang" "hangs" "hung" "hanging" "hung")
	("have" "has" "had" "having" "had")
	("hear" "hears" "heard" "hearing" "heard")
	("hide" "hides" "hid" "hiding" "hidden")
	("hit" "hits" "hit" "hitting" "hit")
	("hold" "holds" "held" "holding" "held")
	("hurt" "hurts" "hurt" "hurting" "hurt")
	("input" "inputs" "input" "inputting" "input")
	("keep" "keeps" "kept" "keeping" "kept")
	("kneel" "kneels" "knelt" "kneeling" "knelt")
	("know" "knows" "knew" "knowing" "known")
	("lay" "lays" "laid" "laying" "laid")
	("lead" "leads" "led" "leading" "led")
	("leave" "leaves" "left" "leaving" "left")
	("lend" "lends" "lent" "lending" "lent")
	("let" "lets" "let" "letting" "let")
	("light" "lights" "lit" "lighting" "lit")
	("lose" "loses" "lost" "losing" "lost")
	("make" "makes" "made" "making" "made")
	("mean" "means" "meant" "meaning" "meant")
	("meet" "meets" "met" "meeting" "met")
	("mislay" "mislays" "mislaid" "mislaying" "mislaid")
	("mislead" "misleads" "misled" "misleading" "misled")
	("misread" "misreads" "misread" "misreading" "misread")
	("mistake" "mistakes" "mistook" "mistaking" "mistaken")
	("misunderstand" "misunderstands" "misunderstood" "misunderstanding" "misunderstood")
	("offset" "offsets" "offset" "offsetting" "offset")
	("outdo" "outdoes" "outdid" "outdoing" "outdone")
	("outgrow" "outgrows" "outgrew" "outgrowing" "outgrown")
	("output" "outputs" "output" "outputting" "output")
	("outrun" "outruns" "outran" "outrunning" "outrun")
	("outsell" "outsells" "outsold" "outselling" "outsold")
	("overcome" "overcomes" "overcame" "overcoming" "overcome")
	("overdo" "overdoes" "overdid" "overdoing" "overdone")
	("overeat" "overeats" "overate" "overeating" "overeaten")
	("overhang" "overhangs" "overhung" "overhanging" "overhung")
	("overhear" "overhears" "overheard" "overhearing" "overheard")
	("override" "overrides" "overrode" "overriding" "overridden")
	("overrun" "overruns" "overran" "overrunning" "overrun")
	("oversee" "oversees" "oversaw" "overseeing" "overseen")
	("oversleep" "oversleeps" "overslept" "oversleeping" "overslept")
	("overtake" "overtakes" "overtook" "overtaking" "overtaken")
	("overthrow" "overthrows" "overthrew" "overthrowing" "overthrown")
	("partake" "partakes" "partook" "partaking" "partaken")
	("pay" "pays" "paid" "paying" "paid")
	("put" "puts" "put" "putting" "put")
	("quit" "quits" "quit" "quitting" "quit")
	("read" "reads" "read" "reading" "read")
	("rebuild" "rebuilds" "rebuilt" "rebuilding" "rebuilt")
	("redo" "redoes" "redid" "redoing" "redone")
	("remake" "remakes" "remade" "remaking" "remade")
	("repay" "repays" "repaid" "repaying" "repaid")
	("rerun" "reruns" "reran" "rerunning" "rerun")
	("resell" "resells" "resold" "reselling" "resold")
	("reset" "resets" "reset" "resetting" "reset")
	("retake" "retakes" "retook" "retaking" "retaken")
	("retell" "retells" "retold" "retelling" "retold")
	("rethink" "rethinks" "rethought" "rethinking" "rethought")
	("rewind" "rewinds" "rewound" "rewinding" "rewound")
	("rewrite" "rewrites" "rewrote" "rewriting" "rewritten")
	("rid" "rids" "rid" "ridding" "rid")
	("ride" "rides" "rode" "riding" "ridden")
	("ring" "rings" "rang" "ringing" "rung")
	("rise" "rises" "rose" "rising" "risen")
	("run" "runs" "ran" "running" "run")
	("say" "says" "said" "saying" "said")
	("see" "sees" "saw" "seeing" "seen")
	("seek" "seeks" "sought" "seeking" "sought")
	("sell" "sells" "sold" "selling" "sold")
	("send" "sends" "sent" "sending" "sent")
	("set" "sets" "set" "setting" "set")
	("sew" "sews" "sewed" "sewing" "sewn")
	("shake" "shakes" "shook" "shaking" "shaken")
	("shed" "sheds" "shed" "shedding" "shed")
	("shine" "shines" "shone" "shining" "shone")
	("shoot" "shoots" "shot" "shooting" "shot")
	("show" "shows" "showed" "showing" "shown")
	("shrink" "shrinks" "shrank" "shrinking" "shrunk")
	("shut" "shuts" "shut" "shutting" "shut")
	("sing" "sings" "sang" "singing" "sung")
	("singe" "singes" "singed" "singeing" "singed")
	("sink" "sinks" "sank" "sinking" "sunk")
	("sit" "sits" "sat" "sitting" "sat")
	("slay" "slays" "slew" "slaying" "slain")
	("sleep" "sleeps" "slept" "sleeping" "slept")
	("slide" "slides" "slid" "sliding" "slid")
	("sling" "slings" "slung" "slinging" "slung")
	("slit" "slits" "slit" "slitting" "slit")
	("sow" "sows" "sowed" "sowing" "sown")
	("speak" "speaks" "spoke" "speaking" "spoken")
	("speed" "speeds" "sped" "speeding" "sped")
	("spend" "spends" "spent" "spending" "spent")
	("spin" "spins" "spun" "spinning" "spun")
	("spit" "spits" "spat" "spitting" "spat")
	("split" "splits" "split" "splitting" "split")
	("spread" "spreads" "spread" "spreading" "spread")
	("spring" "springs" "sprang" "springing" "sprung")
	("stand" "stands" "stood" "standing" "stood")
	("steal" "steals" "stole" "stealing" "stolen")
	("stick" "sticks" "stuck" "sticking" "stuck")
	("sting" "stings" "stung" "stinging" "stung")
	("stink" "stinks" "stank" "stinking" "stunk")
	("strew" "strews" "strewed" "strewing" "strewn")
	("stride" "strides" "strode" "striding" "stridden")
	("strike" "strikes" "struck" "striking" "struck")
	("string" "strings" "strung" "stringing" "strung")
	("strive" "strives" "strove" "striving" "striven")
	("sublet" "sublets" "sublet" "subletting" "sublet")
	("swear" "swears" "swore" "swearing" "sworn")
	("sweep" "sweeps" "swept" "sweeping" "swept")
	("swell" "swells" "swelled" "swelling" "swollen")
	("swim" "swims" "swam" "swimming" "swum")
	("swing" "swings" "swung" "swinging" "swung")
	("take" "takes" "took" "taking" "taken")
	("teach" "teaches" "taught" "teaching" "taught")
	("tear" "tears" "tore" "tearing" "torn")
	("tell" "tells" "told" "telling" "told")
	("think" "thinks" "thought" "thinking" "thought")
	("throw" "throws" "threw" "throwing" "thrown")
	("thrust" "thrusts" "thrust" "thrusting" "thrust")
	("tread" "treads" "trod" "treading" "trodden")
	("undercut" "undercuts" "undercut" "undercutting" "undercut")
	("undergo" "undergoes" "underwent" "undergoing" "undergone")
	("underlie" "underlies" "underlay" "underlying" "underlain")
	("understand" "understands" "understood" "understanding" "understood")
	("undertake" "undertakes" "undertook" "undertaking" "undertaken")
	("underwrite" "underwrites" "underwrote" "underwriting" "underwritten")
	("undo" "undoes" "undid" "undoing" "undone")
	("unwind" "unwinds" "unwound" "unwinding" "unwound")
	("uphold" "upholds" "upheld" "upholding" "upheld")
	("upset" "upsets" "upset" "upsetting" "upset")
	("wake" "wakes" "woke" "waking" "woken")
	("wear" "wears" "wore" "wearing" "worn")
	("weave" "weaves" "wove" "weaving" "woven")
	("weep" "weeps" "wept" "weeping" "wept")
	("win" "wins" "won" "winning" "won")
	("wind" "winds" "wound" "winding" "wound")
	("withdraw" "withdraws" "withdrew" "withdrawing" "withdrawn")
	("withhold" "withholds" "withheld" "withholding" "withheld")
	("withstand" "withstands" "withstood" "withstanding" "withstood")
	("wring" "wrings" "wrung" "wringing" "wrung")
	("write" "writes" "wrote" "writing" "written")))

(setq *irreg-adjs*
      ;; (root comparative superlative)
      '(("bad" "worse" "worst")
	("badly" "worse" "worst")
	("far" "further" "furthest")
	("good" "better" "best")
	("ill" "worse" "worst")
	("little" "less" "least")
	("many" "more" "most")
	("much" "more" "most")
	("well" "better" "best")))

;; The next lists are about what cannot be seen in the spelling of a word.

(setq *doubling-words*
      ;; Words of several syllables that double their last consonant before -ed, -ing, -er and -est,
      ;; because the last syllable is stressed (prefer, preferred) or is a word of its own (kidnapped).
      ;; Words of one syllable need not be listed (plan, planned).
      '("abet" "abhor" "abut" "acquit" "admit" "allot" "annul" "aver" "befit" "bestir" "commit"
	"compel" "concur" "confer" "control" "debar" "debug" "defer" "demur" "deter" "diagram"
	"disbar" "disinter" "dispel" "eavesdrop" "embed" "emit" "entrap" "equip" "excel"
	"expel" "extol" "format" "handicap" "hobnob" "impel" "incur" "infer" "inter" "kidnap"
	"leapfrog" "occur" "omit" "outfit" "outstrip" "outwit" "overlap" "overstep" "patrol"
	"permit" "prefer" "program" "propel" "readmit" "rebel" "rebut" "recap" "recommit"
	"recur" "refer" "refit" "regret" "remit" "repel" "replan" "resubmit" "retransmit"
	"retrofit" "rewrap" "sandbag" "submit" "transfer" "transmit" "underpin" "unplug"
	"unwrap" "unzip" "wiretap" "worship" "zigzag"))

(setq *words-in-oes*
      ;; Words in consonant + o that take -es (heroes, he echoes). The others take -s (photos, pianos).
      '("antihero" "buffalo" "cargo" "domino" "echo" "embargo" "go" "hero" "mango" "mosquito"
	"motto" "no" "potato" "superhero" "tomato" "tornado" "torpedo" "veto" "volcano"))

(setq *compound-heads*
      ;; Compounds in one word that end like this have the plural of this last part:
      ;; policeman, grandchild, bookshelf.  Exceptions (human) are listed in *irreg-plurals*.
      '("man" "child" "foot" "tooth" "mouse" "wife" "knife" "shelf" "wolf" "loaf" "fish" "deer"
	"sheep"))

(setq *irreg-degrees*
      ;; (word er/more): words compared in another way than their form says (INFLECTED-DEGREE-P in
      ;; linearize3.lisp).
      '(("clever" "er") ("early" "er")
	("fun" "more") ("known" "more") ("like" "more") ("lost" "more") ("real" "more")
	("right" "more") ("torn" "more") ("worn" "more") ("worth" "more") ("wrong" "more")))

(setq *irreg-articles*
      ;; (word a/an): words that sound different from what their first letter says.
      ;; What can be told by a rule (numbers, u as in university, letters read one by one as in NBA) is
      ;; in linearize3.lisp, AN-BEFORE-P.
      '(;; h is not heard
	("hour" "an") ("hours" "an") ("hourly" "an")
	("hourglass" "an") ("hourlong" "an") ("heir" "an")
	("herb" "an") ("herbs" "an") ("herbal" "an")
	("heirs" "an") ("heiress" "an") ("heirloom" "an")
	("honest" "an") ("honestly" "an") ("honesty" "an")
	("honor" "an") ("honorable" "an") ("honorary" "an")
	("honorarium" "an") ("honored" "an") ("honoree" "an")
	("honorific" "an") ("honoring" "an") ("honour" "an")
	("honourable" "an") ("honoured" "an")
	;; o sounds like w
	("one" "a") ("once" "a") ("oneself" "a") ("oneness" "a") ("ouija" "a")
	;; Letters read one by one, though they could be read as a word (the rule says "a NATO member")
	("EU" "an") ("FAQ" "an") ("HIV" "an") ("LA" "an")
	("LED" "an") ("MA" "an") ("MIT" "an") ("NIH" "an")
	("ROI" "an") ("SAT" "an") ("SEC" "an") ("SOS" "an") ("SUV" "an")
	;; and words that could be read letter by letter
	("SCSI" "a") ("STEM" "a") ("SWAT" "a") ("UNESCO" "a")))

(setq *verb-particles*
      ;; In a verb of several words the first one is inflected if one of these follows: come from, line up.
      '("about" "across" "after" "against" "ahead" "along" "apart" "around" "as" "aside" "at"
	"away" "back" "behind" "between" "beyond" "by" "down" "for" "forth" "forward" "from"
	"in" "into" "like" "of" "off" "on" "onto" "out" "over" "past" "through" "to" "together"
	"toward" "towards" "under" "up" "upon" "with" "without"))

(setq *negative-contractions*
      ;; (verb contraction [only before this word])
      ;; Must not, might not and shall not stay: mustn't, mightn't and shan't are rare in American texts.
      '(("am" "aren't" "I")		; Aren't I right?
	("are" "aren't") ("can" "can't") ("could" "couldn't") ("did" "didn't")
	("do" "don't") ("does" "doesn't") ("had" "hadn't") ("has" "hasn't")
	("have" "haven't") ("is" "isn't") ("need" "needn't") ("should" "shouldn't")
	("was" "wasn't") ("were" "weren't") ("will" "won't") ("would" "wouldn't")))

(setq *contractions*
      ;; (verb contraction words that take it...)
      ;; Not let's: the input does not tell Let us go! from Let us in!
      '(("am" "'m" "I")
	("are" "'re" "you" "we" "they")
	("had" "'d" "I" "you" "he" "she" "it" "we" "they" "who")
	("has" "'s" "he" "she" "it" "that" "there" "who")	; not what: What has Ruth opened?
	("have" "'ve" "I" "you" "we" "they")
	("is" "'s" "he" "she" "it" "that" "there" "here" "who" "what" "where" "how")
	("will" "'ll" "I" "you" "he" "she" "it" "we" "they" "that" "there" "who")
	("would" "'d" "I" "you" "he" "she" "it" "we" "they" "who")))

(setq *small-words*
      '("a" "an" "and" "as" "at" "but" "by" "for" "from" "in" "into" "nor" "of" "on" "or"
	"the" "to" "with"))

(setq *pronouns-person*
      ;;(key(third) first second)
      '(("he" "I" "you")))

(setq *pronouns-gender*
      ;;(key(masculine) feminine neuter)
      '(("he" "she" "it")))

(setq *pronouns-number*
      ;;(key(sing) plural)
      '(("I" "we")
	("he" "they")
	("she" "they")
	("it" "they")))

(setq *pronouns-case*
;;(key(subjective) objective possessive reflexive possessive-determiner)
      '(("I" "me" "mine" "myself" "my")
	("you" "you" "yours" "yourself" "your")
	("he" "him" "his" "himself" "his")
	("she" "her" "hers" "herself" "her")
	("it" "it" "its" "itself" "its")
	("we" "us" "ours" "ourselves" "our")
	("they" "them" "theirs" "themselves" "their")))

;; Lexfetch is the function called during linearization
;; to retrieve information from the lexicon
(defun lexfetch (key property)
  "Retrieve information from the lexicon.
  Called during linearization.
  Properties can be:
  verb : present-third-person-singular past present-participle past-participle
  noun : plural
  adjective, adverb : comparative superlative, degree (er or more, against the rule)
  pronoun : subjective objective possessive reflexive possessive-determiner
  any word : a-an (the article it takes against the rule)
             doubles-final (preferred) oes (heroes, he echoes)."
  (cdr (safe-assoc property (gethash key *dictionary*))))


(defun lexstore (key property value)
  "Stores irregular lexical information into lexicon.
  For the possible properties cf lexfetch."
  (let ((oldvalue (lexfetch key property)))
       (if oldvalue
	   (rplacd (safe-assoc property (gethash key *dictionary*)) value)
	   (setf (gethash key *dictionary*)
		 (acons property value (gethash key *dictionary*))))))

(defun store-plurals (list)
  (mapc #'(lambda (x) (lexstore (car x) 'plural (cadr x)))
	list))

(defun store-verbs (list)
  (mapc #'(lambda (x)
	    (let ((key (car x)))
	      (lexstore key 'present-third-person-singular (second x))
	      (lexstore key 'past (third x))
	      (lexstore key 'present-participle (fourth x))
	      (lexstore key 'past-participle (fifth x))))
	list))

(defun store-adjs (list)
  (mapc #'(lambda (x)
	    (let ((key (car x)))
	      (lexstore key 'comparative (second x))
	      (lexstore key 'superlative (third x))))
	list))

(defun store-articles (list)
  (mapc #'(lambda (x) (lexstore (car x) 'a-an (cadr x)))
	list))

(defun store-degrees (list)
  (mapc #'(lambda (x) (lexstore (car x) 'degree (cadr x)))
	list))

(defun store-words (property words)
  "Note that each of WORDS has PROPERTY (doubles-final or oes)."
  (mapc #'(lambda (word) (lexstore word property t))
	words))

(defun store-pronouns ()
  (mapc #'(lambda (x)
	    (let ((key (car x)))
	      (lexstore key 'first (second x))
	      (lexstore key 'second (third x))))
	*pronouns-person*)
  (store-plurals *pronouns-number*)
  (mapc #'(lambda (x)
	    (let ((key (car x)))
	      (lexstore key 'feminine (second x))
	      (lexstore key 'neuter (third x))))
	*pronouns-gender*)
  (mapc #'(lambda (x)
	    (let ((key (car x)))
	      (lexstore key 'objective (second x))
	      (lexstore key 'possessive (third x))
	      (lexstore key 'reflexive (fourth x))
	      (lexstore key 'possessive-determiner (fifth x))))
	*pronouns-case*))


(defun initialize-lexicon (&optional size)
  (setq *dictionary* (make-hash-table :test #'equal
				      :size (cond (size) (t '200))))
  (store-plurals *irreg-plurals*)
  (store-verbs *irreg-verbs*)
  (store-adjs *irreg-adjs*)
  (store-articles *irreg-articles*)
  (store-degrees *irreg-degrees*)
  (store-words 'doubles-final *doubling-words*)
  (store-words 'oes *words-in-oes*)
  (store-pronouns))

(initialize-lexicon)


;; -----------------------------------------------------------------------
(provide "$fug5/lexicon")
;; -----------------------------------------------------------------------
