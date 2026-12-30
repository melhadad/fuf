;;; -*- Mode:Lisp; Syntax:Common-Lisp; Package:FUG5 -*-
;;; -----------------------------------------------------------------------
;;; File:         LINEARIZE3.L
;;; Description:  Linearizer and Morphology for FUG5
;;; Author:       Michael Elhadad
;;; Created:      16-Oct-88
;;; Modified:     03-Nov-89 (ME: checked lex is a string - convert otw)
;;;               30 Apr 90: moved exports to fug5
;;;               10 May 90: path is a special type.
;;;               03 May 91: add support for ordinal and cardinal
;;;               05 May 91: allow for paths in patterns in linearize
;;;               21 May 91: added relative pronouns
;;;               16 Aug 91: fixed linearize to support paths in patterns.
;;;               18 Aug 91: use attr-p instead of symbolp
;;;               09 Oct 91: use digit inside cardinal to distinguish
;;;                          between 20 and twenty.
;;;               26 Dec 91: added fraction
;;;               27 Dec 91: accept specializations of plural.
;;;               28 Dec 91: accept specializations of pronoun.
;;;               21 Jul 92: add (digit roman) to cardinal and ordinal.
;;;               13 Sep 92: fixed punctuate to avoid Jr..
;;;               26 Oct 92: added capitalize processing.
;;;               22 Nov 92: fixed bug in punctuate with sequences of
;;;                          punctuation (ex: 114th St., Manhattan).
;;;               26 Oct 93: use cat-attribute instead of 'cat
;;;                          update callers of call-linearizer.
;;;               29 Dec 93: changed punctuate to avoid sentences finishing
;;;                          in ",".
;;;               01 Dec 95: Added HTML support (from a draft by Charles
;;;                          Brendan theorist@cs.utexas.edu)
;;;               25 Dec 95: Use subsume in morphology (recognize all
;;;                          specializations of normal cats)
;;;                          Do not add punctuation at the end of sentences
;;;                          if they already have one.
;;;               01 May 96: Added binding treatment,
;;;                          comparative and superlative (Yael)
;;;                          For comparative and superlatives,
;;;                          see also changes in lexicon.l
;;;               28 Dec 26: For SURGE 2.4:
;;;                          a or an by the sound of the next word: an American,
;;;                          an hour, a university, an 8, an NBA team (an-before-p);
;;;                          (a-an an) and (a-an a) on every word; another.
;;;                          Consonants are doubled by syllable (form-past, form-ing,
;;;                          form-adj, pluralize): visited, preferred, quizzes.
;;;                          Plural of compounds, verbs with a particle.
;;;                          Pronouns: animate follows from gender; yourselves;
;;;                          whom for a reflexive; it for the gender neuter, even
;;;                          if animate is yes.
;;;                          Fixed morph-fraction for halves.
;;;                          -er or more by the form of the word (inflected-degree-p).
;;;                          After SURGE 2.3 (Charles Callaway):
;;;                          contractions, by the feature formality; cannot; quotes;
;;;                          end-punctuation; capitalize title, every-word, all-words;
;;;                          append-before, append-after and join in punctuation;
;;;                          prefix, percent, number-units and format of numbers.
;;;                          Question mark also if the mood is a path (conjunctions).
;;;               29 Dec 26: A dual pronoun is plural: them, themselves.
;;;                          Ever after an e: wherever, whosever.
;;;                          moved and moved-here: a constituent is said in another
;;;                          place than its own (moved-p).
;;;               30 Dec 26: No comma after a dash or an opening quote, no dash before
;;;                          the end of a sentence (drop-marks-at-dashes).
;;; Package:      FUG5
;;; Status:       Experimental
;;; -----------------------------------------------------------------------
;;; FUF - a functional unification-based text generation system. (Ver. 5.4)
;;;
;;; Copyright (c) 1987-2027 by Michael Elhadad.
;;;
;;; Released under the MIT License. See the file LICENSE.
;;; -----------------------------------------------------------------------


(in-package "FUG5")
(format t "Linearizer with HTML support...~%")

(defmacro string-append (&rest strings)
  "Append s1 to s2"
  `(concatenate 'string ,@strings))

;; ------------------------------------------------------------
;; TOP LEVEL : (call-linearizer fd)
;; Original by Jay Meyer (USC/ISI)
;; ------------------------------------------------------------
(defun call-linearizer (list &key (cat-attribute *cat-attribute*))
  (let ((*input* list)
	(*unknown-cat* nil))
    (declare (special *input* *unknown-cat*))
    (if (leaf-p list)
	(list "<fail>")
      (values
       (capitalize
	(punctuate (contract (linearize list (make-path) :cat-attribute cat-attribute))
		   (subsume 'interrogative (incr-gdp 'mood list (make-path)))
		   (incr-gdp 'end-punctuation list (make-path)))
	(incr-gdp 'capitalize list (make-path)))
       *unknown-cat*))))



;; ------------------------------------------------------------
;; CAPITALIZE and PUNCTUATE
;; Original written by Jay Meyer (USC/ISI)
;; ------------------------------------------------------------
(defun CAPITALIZE (words &optional method)
  "Capitalizes WORDS, a list of strings. METHOD is the value of the feature capitalize:
     no          leave the words as they are
     title       The House of Cards (*small-words* only at the start and at the end)
     every-word  The House Of Cards
     all-words   THE HOUSE OF CARDS
   With any other value, or none, only the first word is capitalized."
  (case method
    ((no none) words)
    (title      (map-words #'(lambda (word edge)
			       (if (or edge (not (member word *small-words* :test #'string-equal)))
				   (capitalize-word word)
				 word))
			   words))
    (every-word (map-words #'(lambda (word edge) (declare (ignore edge)) (capitalize-word word))
			   words))
    (all-words  (map-words #'(lambda (word edge) (declare (ignore edge)) (string-upcase word))
			   words))
    (t          (let ((first (position-if #'spoken-p words)))
		  (if first
		      (append (subseq words 0 first)
			      (list (capitalize-word (nth first words)))
			      (nthcdr (1+ first) words))
		    words)))))

(defun CAPITALIZE-WORD (word)
  "Capitalizes the first letter of WORD, which may come after a bracket or a quote.
   Words with a capital inside, like iPhone and mRNA, are left as they are."
  (let* ((start (position-if #'alphanumericp word))
	 (end (and start (or (position-if-not #'alphanumericp word :start start) (length word)))))
    (if (and start (notany #'upper-case-p (subseq word start end)))
	(string-append (subseq word 0 start)
		       (string (char-upcase (char word start)))
		       (subseq word (1+ start)))
      word)))

(defun MAP-WORDS (function strings)
  "Applies FUNCTION to every word of STRINGS; one string may have several words (New York).
   The second argument of FUNCTION tells whether the word is the first or the last one."
  (let* ((words (mapcar #'split-words strings))
	 (total (count-if #'spoken-p (apply #'append words)))
	 (n 0))
    (mapcar #'(lambda (words)
		(format nil "~{~a~^ ~}"
			(mapcar #'(lambda (word)
				    (cond ((spoken-p word)
					   (incf n)
					   (funcall function word (or (= n 1) (= n total))))
					  (t word)))
				words)))
	    words)))

(defun SPLIT-WORDS (string)
  "The list of the words of STRING."
  (let ((space (position #\Space string)))
    (if space
	(cons (subseq string 0 space) (split-words (subseq string (1+ space))))
      (list string))))

(defun punctuation (letter)
  (member letter '(#\, #\. #\; #\: #\! #\?)))

(defun TAG-P (word)
  "Is WORD an html tag?"
  (and (eql (char word 0) #\<) (eql (last-char word) #\>)))

(defun OPENS-P (word)
  "Does the next word follow WORD without a space? After an opening bracket or quote, $ and html tags."
  (or (eq word *opening-quote*)
      (find (last-char word) "([`")
      (string= word "$")
      (tag-p word)))

(defun CLOSES-P (word)
  "Does WORD follow the last one without a space? A closing bracket or quote, %, and 's, 'll..."
  (or (eq word *closing-quote*)
      (find (char word 0) ")]>%")
      (every #'(lambda (letter) (eql letter #\')) word)
      (member word '("'s" "'m" "'re" "'ve" "'d" "'ll" "'t") :test #'string-equal)))

(defun VOWEL (char)
  (find char "aeiou" :test #'char-equal))

(defun last-char (str)
  (char str (- (length str) 1)))

(defun butlast-char (str)
  (subseq str 0 (- (length str) 1)))

(defun punctuation-word (word)
  "Is WORD punctuation only? It can have several marks: ..."
  (and (stringp word)
       (every #'punctuation word)))

;; A or an
;; ------------------------------------------------------------
;; The article depends on how the next word sounds, not on how it is written.

(defun SPOKEN-P (string)
  "Is STRING a word? As opposed to punctuation, brackets, quotes, html tags and the marks of CONTRACT."
  (and (stringp string)
       (some #'alphanumericp string)
       (not (tag-p string))))

(defun CHOOSE-ARTICLES (words)
  "Replaces the indefinite article in WORDS by a, an, or another."
  (let ((result nil))
    (while words
      (let ((word (pop words)))
	(when (string-equal word *indefinite-article*)
	  (let ((capital (upper-case-p (char word 0))))
	    (setq word (cond ((equal (car words) "other") (pop words) "another")
			     (t (indefinite-article words))))
	    (when capital
	      (setq word (capitalize-word word)))))
	(push word result)))
    (nreverse result)))

(defun INDEFINITE-ARTICLE (words)
  "a or an, for the WORDS that follow it. The feature a-an of the next word decides, if there is one."
  (let ((next (find-if #'spoken-p words)))
    (if (and next
	     (case (article-mark next)
	       (an t)
	       (a nil)
	       (t (an-before-p (subseq next (position-if #'alphanumericp next))))))
	"an" "a")))

(defun AN-BEFORE-P (word)
  "Does the indefinite article become an before WORD?
   1. The lexicon knows the exceptions: an hour, a one-way street, an MIT student.
   2. Numbers are read out: an 8, an 11th, an 1800-seat hall; a 10, a 1,800.
   3. Some letters are read one by one: an X-ray, an NBA team, an n-gram, a U-turn.
   4. u and eu may sound like you: a university, a European; an unusual, an urgent.
   5. All others go by their first letter."
  (let* ((end (or (position-if-not #'alphanumericp word) (length word)))
	 (start (subseq word 0 end))	; well-known -> well
	 (next (if (< end (length word)) (char word end)))
	 (exception (or (lexfetch start 'a-an) (lexfetch (string-downcase start) 'a-an))))
    (cond (exception (string= exception "an"))
	  ((digit-char-p (char start 0)) (number-starts-with-vowel-p word))
	  ((read-letter-by-letter-p start next) (find (char start 0) "AEFHILMNORSX" :test #'char-equal))
	  ((sounds-like-you-p (string-downcase start)) nil)
	  (t (vowel (char start 0))))))

(defun NUMBER-STARTS-WITH-VOWEL-P (word)
  "Is the number at the start of WORD read as eight..., eighty..., eleven... or eighteen...?"
  (let* ((digits (subseq word 0 (position-if-not #'digit-char-p word)))
	 (n (length digits))
	 ;; The digits that are read first: 11 in 11,000 and in 11000; 18 in 1845 (but 1 in 1,845)
	 (first (if (and (= n 4) (member (subseq digits 0 2) '("11" "18") :test #'string=))
		    (subseq digits 0 2)
		  (subseq digits 0 (1+ (mod (1- n) 3))))))
    (or (char= (char first 0) #\8)
	(member first '("11" "18") :test #'string=))))

(defun READ-LETTER-BY-LETTER-P (start next)
  "Is START, a word or the first part of one, read as letters? NEXT is the character after it, or nil.
   Yes for one letter (X-ray), for a word without vowels (html), and for capitals that cannot be read
   as a word (NBA, PhDs, but not NATO)."
  (let ((capitals (or (position-if-not #'(lambda (c) (or (upper-case-p c) (digit-char-p c))) start)
		      (length start))))
    (cond ((= (length start) 1) (not (eql next #\')))	; but L'Oreal
	  ((notany #'(lambda (c) (find c "aeiouy" :test #'char-equal)) start)
	   (and (not (eql next #\.))		; but mr., st.
		(or (string= start (string-downcase start)) (> capitals 1))))
	  ((and (> capitals 1) (<= capitals 4)) (not (vowel (char start 1)))))))

(defun SOUNDS-LIKE-YOU-P (start)
  "Does START, in lower case, begin with u or eu as in university and European?"
  (flet ((starts-with (&rest prefixes)
	   (some #'(lambda (prefix)
		     (and (>= (length start) (length prefix))
			  (string= prefix start :end2 (length prefix))))
		 prefixes)))
    (or (starts-with "eu" "ew")
	(string= start "uk")
	(starts-with "ubiq" "ufo" "uganda" "ukr" "uku" "unani" "unary" "utah" "uv"
		     "ura" "ure" "uri" "uro" "uru" "usa" "use" "usi" "usu" "ute" "uti" "uto")
	(and (starts-with "uni")	; not when it is un + i...: unimportant, uninvited
	     (or (starts-with "unidi" "unimo")
		 (not (starts-with "unid" "unign" "unill" "unim" "unin" "unir" "uniss")))))))


;; ------------------------------------------------------------
;; Marks: punctuation, brackets and quotes.
;; The quotes are `` and '', or " for both.
;; ------------------------------------------------------------

(defun SEPARATE-MARKS (words)
  "Separates the marks that are given in one string: ,'' becomes , and ''.
   The quotes \" open and close in turn."
  (let ((inside nil))
    (flet ((separate (word)
	     (let ((marks nil) (start 0))
	       (dotimes (i (length word))
		 (let ((this (char word i))
		       (next (if (< (1+ i) (length word)) (char word (1+ i)))))
		   (unless (and next (or (char= this next)
					 (not (or (find this "()[]`'\"") (find next "()[]`'\"")))))
		     (push (subseq word start (1+ i)) marks)
		     (setq start (1+ i)))))
	       (nreverse marks))))
      (mapcan #'(lambda (word)
		  (if (or (spoken-p word) (tag-p word))
		      (list word)
		    (mapcar #'(lambda (mark)
				(cond ((string= mark "\"")
				       (setq inside (not inside))
				       (if inside *opening-quote* *closing-quote*))
				      (t mark)))
			    (separate word))))
	      words))))

(defun CLOSING-QUOTE-P (word)
  (or (eq word *closing-quote*) (equal word "''")))

(defun END-SENTENCE (words end)
  "Adds the punctuation END to WORDS, unless they end in punctuation already.
   A period goes before the closing quote: Ruth said, ``The letter is open.''"
  (let* ((ending (reverse words))
	 (quote (when (closing-quote-p (car ending)) (list (pop ending)))))
    (cond ((and ending (punctuation-word (car ending)) (not (equal (car ending) ",")))
	   words)
	  ;; at 5 p.m. has its period
	  ((and ending (equal end ".") (eql (last-char (car ending)) #\.))
	   words)
	  (t
	   (when (equal (car ending) ",") (pop ending))
	   (append (reverse ending)
		   (if (equal end ".") (cons end quote) (append quote (list end))))))))

(defun MOVE-QUOTES (words)
  "Commas and periods go before the closing quote, as in American texts: ``I know,'' said Ruth."
  (cond ((null words) nil)
	((and (closing-quote-p (car words)) (member (cadr words) '("," ".") :test #'equal))
	 (list* (cadr words) (car words) (move-quotes (cddr words))))
	(t (cons (car words) (move-quotes (cdr words))))))

(defun DROP-WEAK-MARKS (words)
  "Commas and periods disappear after ? and !: ``Is it open?'' asked Ruth."
  (mapcan #'(lambda (last word)
	      (unless (and last (punctuation-word last) (find (last-char last) "?!")
			   (member word '("," ".") :test #'equal))
		(list word)))
	  (cons nil words)
	  words))

(defun CAPITALIZE-AFTER-MARKS (words)
  "A sentence starts after ! and ?: Oh! The letter is open."
  (mapcar #'(lambda (last word)
	      (if (and last (punctuation-word last) (find (last-char last) "?!") (spoken-p word))
		  (capitalize-word word)
		word))
	  (cons nil words)
	  words))

(defun DROP-MARKS-AT-DASHES (words)
  "No comma after a dash, an opening quote or an opening bracket: Ruth said, ``However, Peter slept.''
   No dash before the mark that ends the sentence, and never two: Ruth slept -- however."
  (mapcan #'(lambda (last word next)
	      (unless (or (and (equal word ",") last
			       (or (equal last "--") (eq last *opening-quote*) (find (last-char last) "([`")))
			  (and (equal word "--")
			       (or (equal last "--") (member next '("." "?" "!") :test #'equal))))
		(list word)))
	  (cons nil words)
	  words
	  (append (cdr words) (list nil))))

;; ------------------------------------------------------------
;; Rules:
;; 1/ don't put spaces after opening brackets and quotes.
;; 2/ don't put spaces before closing brackets and quotes, and filter out ",)" into ")".
;; 3/ don't put spaces before punctuation.
;; 4/ filter out ",p" into "p" for every punctuation p
;; 5/ filter out ".p." into ".p" except ".." into "."
;; 6/ for all other "pq", "q"
(defun PUNCTUATE (sentence question-flag &optional end)
  "Joins the words of SENTENCE: chooses a or an, puts spaces and marks at the right places,
   and ends the sentence with END, or with ? if QUESTION-FLAG, or with a period.
   If END is none, nothing is added."
  (setf sentence (separate-marks (remove "" sentence :test #'equalp)))

  ;; Remove punctuation at beginning of sentence
  (while (and sentence (punctuation (char (car sentence) 0)))
    (let ((x (car sentence)))
      (while (and (not (equal x "")) (punctuation (char x 0)))
	(setq x (subseq x 1)))
      (if (equal x "")
	(setf sentence (cdr sentence))
	(setf (car sentence) x))))

  ;; Add punctuation at end of sentence if necessary.
  ;; Hard to do that in grammar because does not know if constituent is
  ;; embedded or not - so leave it to here.
  ;; Only do that if there is not already a punctuation element at the end
  ;; of the sentence
  (unless (eq end 'none)
    (setf sentence (end-sentence sentence (cond ((stringp end) end) (question-flag "?") (t ".")))))

  (setf sentence (capitalize-after-marks
		  (drop-weak-marks (move-quotes (drop-marks-at-dashes (choose-articles sentence))))))

  (if (null sentence)
      (list "<fail>")
    (mapcon
     #'(lambda (words &aux (x (unmark-article (car words))) (y (cadr words)))
	 (cond
	  ((null y) (list x))
	  ;; Rule 1
	  ((opens-p x) (list x))
	  ;; Rule 2
	  ((closes-p y)
	   (list (if (and (equal (last-char x) #\,) (find (char y 0) ")]")) (butlast-char x) x)))
	  ;; Rule 4
	  ((and (equal (last-char x) #\,)
		(punctuation (char y 0)))
	   (list (butlast-char x)))
	  ;; Rule 5
	  ((and (equal (last-char x) #\.)
		(punctuation (char y 0))
		(not (equal (char y 0) #\.)))
	   (list x))
	  ;; Rule 6
	  ((and (punctuation (last-char x))
		(punctuation (char y 0)))
	   (list (butlast-char x)))
	  ;; Rule 3
	  ((punctuation (char y 0))
	   (list x))
	  ;; Default: put a space between words.
	  (t (list x " "))))
     sentence)))


;; ------------------------------------------------------------
;; CONTRACTIONS
;; (formality informal) contracts verbs: Ruth doesn't know. She's tired. Who's opened it?
;; (formality formal) does not: Ruth does not know. She is tired. Ruth cannot go.
;; A constituent that has neither is like the one around it, and the whole FD like *formality*.
;; ------------------------------------------------------------
;; LINEARIZE puts marks between the words. They are symbols, to tell them from words:
;;   formal     the next word is part of a formal constituent.
;;   auxiliary  the next word is the auxiliary have: She's opened it, but She has a letter.
;;   gap        a constituent is missing here: I know how tired she is today.
;;   end        the end of a constituent of several words: The man who opened it is tired.

(defun CONTRACT (words)
  "Contracts WORDS, and removes the marks from them."
  (let ((result nil))
    (while words
      (multiple-value-bind (word rest) (contraction words)
	(when (stringp word)
	  (push word result))
	(setq words rest)))
    (nreverse result)))

(defun CONTRACTION (words &aux (word (car words)) (rest (cdr words)))
  "The first word of WORDS, contracted if it can be, and the words that remain."
  (let* ((negative (contracted-not words))
	 (after-gap (member 'gap rest :test-not #'eq))
	 (auxiliary (eq (car after-gap) 'auxiliary))
	 (after-word (if auxiliary (cdr after-gap) after-gap))
	 (verb (car after-word))
	 (entry (and (stringp word) (stringp verb) (assoc verb *contractions* :test #'string=)))
	 (short (and entry (member word (cddr entry) :test #'string-equal) (second entry))))
    (cond (negative (values negative (cddr words)))
	  ((and (stringp word) (string-equal word "can") (eq (first rest) 'formal) (equal (second rest) "not"))
	   (values (string-append word "not") (cddr rest)))
	  ((and short
		(or auxiliary (not (member verb '("have" "has" "had") :test #'string=)))
		(not (contracted-not after-word))
		(contraction-possible-p word (cdr after-word)))
	   (values (string-append word short) (cdr after-word)))
	  (t (values word rest)))))

(defun CONTRACTED-NOT (words)
  "doesn't, if WORDS starts with does not; nil if it does not start with a verb and not."
  (when (and (stringp (first words)) (equal (second words) "not"))
    (let ((entry (assoc (first words) *negative-contractions* :test #'string-equal)))
      (when (and entry (or (null (third entry)) (equal (third words) (third entry))))
	(if (upper-case-p (char (first words) 0))
	    (capitalize-word (second entry))
	  (second entry))))))

(defun CONTRACTION-POSSIBLE-P (word rest)
  "Can WORD be contracted with a verb before REST? Not when the verb is stressed:
     at the end of a sentence or before punctuation:   I know who she is.
     before a gap, if WORD is the subject:             I know how tired she is today.
     between a question word and a pronoun, if the
     pronoun is last, or if a verb and its object or
     attribute are missing after it (two gaps):        Who is she? Where is it now?"
  (let* ((words (remove-if #'(lambda (word) (or (symbolp word) (opens-p word))) rest))
	 (next (first words))
	 (after-next (rest (member next rest))))
    (cond ((or (null next) (not (spoken-p next))) nil)
	  ((member word '("who" "what" "where" "how") :test #'string-equal)
	   (not (and (member next '("I" "you" "he" "she" "it" "we" "they") :test #'string=)
		     (or (null (second words))
			 (not (spoken-p (second words)))
			 (and (eq (first after-next) 'gap) (eq (second after-next) 'gap))))))
	  (t (not (eq (car rest) 'gap))))))



;; ------------------------------------------------------------
;; LINEARIZER
;; ------------------------------------------------------------

(defun linearize (fd path &key (cat-attribute *cat-attribute*))
  "Linearizes fd (found at level path from the root of the total
       fd) and returns a list of strings.
       Handles gaps and punctuation.
       If a feature (gap xxx) where xxx is not none is found in a
       constituent, the constituent does not appear in the result.
       With (moved yes) it appears in another place: see moved-p.
       The features punctuation have a special effect described
       in documentation of function list-punctuation.
       The feature formality says whether verbs are contracted.
       The result also has the marks that CONTRACT needs."
  (cond
    ((leaf-p fd) nil)
    (t
     (let* ((*formality* (formality fd path))
	    (pattern     (incr-gdp 'pattern fd path))
	    (gap         (or (moved-p fd path) (incr-gdp 'gap fd path)))
	    (punctuation (incr-gdp 'punctuation fd path))
	    (punct-path  (path-extend path 'punctuation))
            (binding     (incr-gdp 'binding fd path))
            (lin-const
	     (cond
	        ((and gap (not (eq gap 'none)))
                 ;; constituent is gapped - don't put it in linearized
	          nil)
                ;;; Here must check the binding feature of the whole NP so it will
                ;;; not recurse into constituents mentioned in its pattern feature.
                ((and binding (not (eq binding 'none)) (subsume 'pro binding))
                 ;; constituent is bound - use a pronoun
                 (list-punctuation
		  punctuation path
		  (list-if-atom (morph-binding fd binding path))))
	        (pattern  ;; recurse on all constituents
	          (let ((order (clean-pattern pattern)))
	            (list-punctuation
		      punctuation punct-path
		      (mapcan
		        #'(lambda (constituent)
		          (let ((new-path (safe-path-extend path constituent))
			        (new-fd
			          (if (attr-p constituent)
			            (incr-gdp constituent fd path)
			            (gdp *input*
				         (absolute-path
				           constituent
				           (path-extend path 'pattern))))))
		            (mark-constituent (linearize new-fd new-path) new-fd new-path)))
		      order))))
	        (t  ;; simple constituent: call morphology
	           (let ((cat (incr-gdp cat-attribute fd path))
		         (lex (incr-gdp 'lex fd path)))
	             (list-punctuation punctuation punct-path
                                       (mark-formal
					(mark-article
					 (morph cat lex fd path
						:cat-attribute cat-attribute)
					 (check-a-an (incr-gdp 'a-an fd path)))))))))
	    (html        (incr-gdp 'html fd path))
            (hpath       (path-extend path 'html)))
	(if (and html
	         (not (eq html 'none)))
            (cons (html-tag html hpath :start)
                  (append  lin-const
                           (list (html-tag html hpath :end))))
          lin-const)))))

(defun FORMALITY (fd path)
  "The formality of the constituent FD: its own, or that of the constituent around it."
  (let ((formality (incr-gdp 'formality fd path)))
    (cond ((subsume 'informal formality) 'informal)
	  ((subsume 'formal formality) 'formal)
	  (t *formality*))))

(defun MOVED-P (fd path)
  "Is FD said in another place?  A constituent with (moved yes) is said only where the feature moved-here leads to it:
   ((pattern (focus verb subject object)) (focus ((pattern (moved-here)) (moved-here {^2 object}))) ...)"
  (and (eq (incr-gdp 'moved fd path) 'yes)
       (not (eq (car (path-last path)) 'moved-here))))

(defun MARK-FORMAL (words)
  "Adds to the WORDS of a constituent without a pattern the marks that CONTRACT needs."
  (if (eq *formality* 'formal)
      (mapcan #'(lambda (word) (list 'formal word)) words)
    words))

(defun MARK-CONSTITUENT (words fd path)
  "Adds to the WORDS of FD, a part of a constituent, the marks that CONTRACT needs."
  (cond ((eq *formality* 'formal) words)
	((null words)
	 (when (or (moved-p fd path) (not (member (incr-gdp 'gap fd path) '(nil none))))
	   (list 'gap)))
	((eq (incr-gdp 'auxiliary fd path) 'yes) (cons 'auxiliary words))
	((> (count-if #'spoken-p words) 1) (append words (list 'end)))
	(t words)))

;; hpath is the path to the html fd within the total fd (to dereference paths
;; when needed)
;; html-fd is an fd with pairs as follows:
;; (<tag> +) where tag can be any string or
;; (<tag> ((<att> <val>) ...)) for html tags with attributes
;; The following special attributes are defined:
;; html-alt: instead of alt (in IMG) to avoid conflict with alt.
;; start-tag: if the HTML tag is to be different from <tag>, give
;;            its value as a string without the <>.
;; end-tag: if the end tag is different from </tag>
;;          set it to none if no end tag is to be used.
;;          eg <a name=index1> or <img src=a.gif>
;; mode is either :start or :end
;; Return: a string with the opening or closing html tag.
(defun html-tag (html-fd hpath mode)
  (let ((res ""))
    (mapc #'(lambda (pair)
              (let* ((vpath (safe-path-extend hpath (car pair)))
                     (att (if (symbolp (car pair))
                              (car pair)
                            (path-last vpath)))
                     (val (incr-gdp (car pair) html-fd hpath)))
                (if (eq mode :start)
                    (setf res (concatenate
                               'string
                               res
                               (html-tag-att att val vpath mode)))
                    (setf res (concatenate
                               'string
                               (html-tag-att att val vpath mode)
                               res)))))
          html-fd)
    res))

(defun html-tag-att (att val vpath mode)
  (case mode
   (:start
    (let ((fd-tag (incr-gdp 'start-tag val vpath)))
      (unless (and fd-tag (not (eq fd-tag 'none)))
              (setf fd-tag att))
      (if (symbolp fd-tag) (setf fd-tag (symbol-name fd-tag)))
      ;; Translate all pairs into att=val strings
      ;; If val is just + just return ""
      (string-append "<" fd-tag (html-tag-att-format val vpath) ">")))
   (:end
    (if (eq val `+)
        (string-append "</" (symbol-name att) ">")
      (let ((fd-tag (incr-gdp 'end-tag val vpath)))
        (if (eq fd-tag 'none)
            ""
          (let ((fd-tag (if (null fd-tag) att fd-tag)))
                (if (symbolp fd-tag)
                    (setf fd-tag (symbol-name fd-tag)))
            (string-append "</" fd-tag ">"))))))))

(defun html-tag-att-format (val vpath)
  (if (eq val '+)
      ""
    (let ((res ""))
      (mapc #'(lambda (pair)
                (let ((modif (car pair)))
                (cond ((not (symbolp modif)))
                      ((eq modif 'start-tag))
                      ((eq modif 'end-tag))
                      (t
                       (let ((modif-val (incr-gdp modif val vpath)))
                         (if (eq modif 'html-alt) (setf modif 'alt))
                         (if (or (numberp modif-val)
                                 (stringp modif-val)
                                 (symbolp modif-val))
                             (setf res (format nil "~a ~a=~s"
                                               res modif modif-val))))))))
            val)
      res)))



;; ------------------------------------------------------------
;; MORPHOLOGY
;; From a draft by Jay Meyer (USC/ISI).
;; Changed by Michael Elhadad.
;; ------------------------------------------------------------
(defun list-if-atom (item)
  "Returns the list of an atom when passed an atom other than nil."
  (if (listp item) item (list item)))

(defun MORPH (cat lex fd path &key (cat-attribute *cat-attribute*))
  "Dispatch according to cat to specialized morphology routine.
       Handles verbs, nouns, pronouns and dets."
  (declare (special *unknown-cat*))
  (unless (stringp lex)
    (setq lex (string-downcase (format nil "~a" lex))))

  ;; Normalize subsumed categories to their normal representative
  (let ((original-cat cat)
	(normal-cat (member-if #'(lambda (c) (subsume c cat))
			       '(adj adv conj modal prep relpro punctuation
				     phrase noun verb pronoun article ordinal
				     cardinal fraction))))
    (if normal-cat
	(setf cat (car normal-cat)))

    (list-if-atom
     (case cat
       ((conj modal prep relpro punctuation phrase) lex)
       ;; YD added here morpholoy of superlative/comparatives.
       ((adj adv) (morph-adj lex
			     (check-superlative (incr-gdp 'superlative fd path))
			     (check-comparative (incr-gdp 'comparative fd path))
                             (check-polarity (incr-gdp 'polarity fd path))
			     (check-inflection (incr-gdp 'inflected fd path))))
       (noun (morph-noun
	      lex
	      (incr-gdp 'number fd path)
	      (incr-gdp 'feature fd path)))
       (verb (morph-verb
	      lex
	      (incr-gdp 'ending fd path)
	      (check-number (incr-gdp 'number fd path))
	      (check-person (incr-gdp 'person fd path))
	      (check-tense (incr-gdp 'tense fd path))))
       (pronoun
	(let ((pronoun-type (incr-gdp 'pronoun-type fd path)))
	  (morph-pronoun
	   lex
	   (if pronoun-type pronoun-type original-cat)
	   (check-case (incr-gdp 'case fd path))
	   (check-gender (incr-gdp 'gender fd path))
	   (check-number (incr-gdp 'number fd path))
	   (check-distance (incr-gdp 'distance fd path))
	   (check-animate (incr-gdp 'animate fd path) (incr-gdp 'gender fd path))
	   (check-person (incr-gdp 'person fd path))
	   (check-restrictive (incr-gdp 'restrictive fd path)))))
       ((article det)
	(morph-determiner
	 lex
	 (incr-gdp 'number fd path)))
       ((ordinal cardinal)
	(morph-numeric lex cat
		       (incr-gdp 'value fd path)
		       (check-digit (incr-gdp 'digit fd path))
		       :prefix (incr-gdp 'prefix fd path)
		       :units (incr-gdp 'number-units fd path)
		       :percent (check-yes (incr-gdp 'percent fd path))
		       :format (incr-gdp 'format fd path)))
       (fraction
	(morph-fraction lex
			(incr-gdp 'num fd path)
			(incr-gdp 'den fd path)
			(incr-gdp 'digit fd path)))
       (t (cond ((member cat (categories-not-unified cat-attribute)) lex)
		(t
		 (push cat *unknown-cat*)
		 (format nil "<unknown cat ~s: ~a>" cat lex))))))))

;; -----------------------------------------------------------------------
;; MORPHOLOGY-HELP
;; -----------------------------------------------------------------------
(defun morphology-help (&optional unknown-cats)
  "Gives feedback to users who have done something wrong with morpho."
  (when unknown-cats
    (format
     t
     "You have used the following categories which are not known ~@
      by the morphology module: ~s~%" unknown-cats))
  (format
   t
   "The categories known by the morphology module are: ~@
    conj, modal, prep, relpro, punctuation, phrase:
              lex is sent unmodified.~@
    adv, adj:     inflected on comparative and superlative.~@
    noun:         agreement done on number and feature.~@
    verb:         agreement done on ending, number, person and tense.~@
    pronoun:      agreement done on pronoun-type, case, gender, number,
              distance, animate and person.~@
    det, article: agreement done on number. A/an is processed.~@
              (a-an an) or (a-an a) on the next word decides between them.~@
    fraction: find string based on num, den (numbers) and digit (yes, roman or no).~@
    ordinal, cardinal: find string based on value (a number) and
              digit (yes, roman or no) to use letters or digits.~%")
  (values))


;; ------------------------------------------------------------
;; Checks: verify validity of features influencing morphology
;; and chooses default values.
;; ------------------------------------------------------------
(defun CHECK-PERSON (person)
  "Returns person, DEFAULT is THIRD."
  (cond ((member person '(first second third)) person)
        (t 'third)))

(defun CHECK-POLARITY (polarity)
  "Return polarity for adjectives, DEFAULT is POSITIVE."
  (cond ((member polarity '(positive negative equal)) polarity)
        (t 'positive)))

(defun CHECK-TENSE (tense)
  "Returns tense, DEFAULT is PRESENT."
  (cond ((member tense '(present past)) tense)
	(t 'present)))

(defun CHECK-NUMBER (number)
  "Returns number, DEFAULT is SINGULAR."
  (cond ((member number '(plural dual not-one)) number)
        (t 'singular)))

(defun CHECK-CASE (case)
  "Returns case, DEFAULT is SUBJECTIVE."
  (cond ((member case '(subjective objective possessive possessive-determiner reflexive))
	 case)
	(t 'subjective)))

(defun CHECK-GENDER (gender)
  "Return gender, DEFAULT is MASCULINE."
  (cond ((member gender '(masculine feminine neuter)) gender)
	(t  'masculine)))

(defun CHECK-DISTANCE (distance)
  "Return distance, DEFAULT is NEAR."
  (cond ((member distance '(near far)) distance)
	(t  'near)))

(defun CHECK-ANIMATE (animate &optional gender)
  "Return animate, DEFAULT is YES for a masculine or feminine GENDER, and NO otherwise."
  (cond ((member animate '(yes no)) animate)
	((member gender '(masculine feminine)) 'yes)
	(t 'no)))

(defun CHECK-A-AN (a-an)
  "Return feature A-AN: a or an is the article wanted before the word.
   DEFAULT is CONSONANT: choose the article by the sound of the word."
  (cond ((member a-an '(a an)) a-an)
	(t 'consonant)))

(defun CHECK-HTML (html)
  "Return feature HTML, DEFAULT is NONE."
  (cond ((null html) 'none)
	(t html)))

(defun CHECK-RESTRICTIVE (restrictive)
  "Return restrictive, DEFAULT is NO"
  (cond ((member restrictive '(yes no)) restrictive)
	(t 'no)))

(defun CHECK-DIGIT (digit)
  "Return digit, DEFAULT is YES"
  (cond ((member digit '(yes no roman)) digit)
	(t 'yes)))

(defun CHECK-YES (value)
  "Is a feature with the values yes and no given, and not no? DEFAULT is NO."
  (not (member value '(nil none no))))

;;; YD -
;;; reflexive
(defun check-reflexive-type (reflexive)
  "Returns reflexivity ty[e - REFLEXIVE or RECIPROCAL, reflexive is DEFAULT"
  (cond ((member reflexive '(reflexive reciprocal)) reflexive)
        (t 'reflexive)))

;;; superlative, compatative
(defun check-superlative (superlative)
  "Retrun superlative, DEFAULT is NO"
  (cond ((member superlative '(yes)) 'superlative)
        (t 'no)))

(defun check-comparative (comperative)
  "Retrun compatrative, DEFAULT is NO"
  (cond ((member comperative '(yes)) 'comparative)
        (t 'no)))

(defun check-inflection (inflection)
  (if (eq inflection 'yes) inflection 'no))
;; ------------------------------------------------------------
;; Specialized Morph. Routines by Jay Meyer (USC/ISI) and Michael Elhadad
;; ------------------------------------------------------------

(defun MORPH-NOUN (word number feature)
  "If feature is possessive, then return the apostrephised form of the noun
   appropriate to the number.
   return word with number suffix."
  (setq word (morph-number word number))
  (cond ((eq feature 'possessive)
	 (cond ((lexfetch word 'possessive))
	       ((and (subsume 'plural number)
		     (eql (elt word (1- (length word))) #\s))
		(concatenate 'string word "'"))
	       (t (concatenate 'string word "'s"))))
	(t word)))

;;=============
;; Morph-procedures for binding- reflexives. (YD)

(defun morph-binding (fd binding path)
  "Returns the correct pronoun - including reflexives, given the features."
  (let* ((forced (incr-gdp 'forced-pronoun fd path))
         (lex (unless forced (incr-gdp 'lex fd path)))
         (pronoun-type (if forced 'personal (incr-gdp 'pronoun-type fd path)))
         (reflexive (incr-gdp 'reflexive-type fd path)))
  (cond ((and (eq binding 'ppro) (or (eq reflexive 'none) (null reflexive)))

         ;;; Here in morph-pronoun, we should also check if it was forced to be
         ;;; a pronoun, if yes, lex should be ignored.
         (morph-pronoun
          lex
          pronoun-type
          (check-case (incr-gdp 'case fd path))
          (check-gender (incr-gdp 'gender fd path))
          (check-number (incr-gdp 'number fd path))
          (check-distance (incr-gdp 'distance fd path))
          (check-animate (incr-gdp 'animate fd path) (incr-gdp 'gender fd path))
          (check-person (incr-gdp 'person fd path))
          (check-restrictive (incr-gdp 'restrictive fd path))))
        (t
         (morph-anaphor
          lex
          (check-case (incr-gdp 'case fd path))
          (check-gender (incr-gdp 'gender fd path))
          (check-number (incr-gdp 'number fd path))
          (check-animate (incr-gdp 'animate fd path) (incr-gdp 'gender fd path))
          (check-person (incr-gdp 'person fd path))
          (check-reflexive-type reflexive))))))

(defun morph-anaphor (lex case gender number animate person reflexive-type)
  "Returns the correct reflexive given the features"
  (cond

        ((eq reflexive-type 'reflexive)
         (when (eq animate 'no) (setq gender 'neuter))
         (when (subsume 'plural number) (setq number 'plural))
         (setq lex "he")
         (unless (eq person 'third)
	   (setq lex (cond ((lexfetch lex person)) (t lex))))
	 (unless (eq number 'singular)
	   (setq lex (cond ((lexfetch lex number)) (t lex))))
	 (unless (eq gender 'masculine)
	   (setq lex (cond ((lexfetch lex gender)) (t lex))))
	 (list (reflexive-pronoun lex number)))

        ((eq reflexive-type 'reciprocal)
         ;;; constraints here should be: 1. (eq person 'plural)
         (when (subsume 'plural number)
               (setq lex "each other"))
         (list lex))))




;; Utils to deal with a-an feature. A-an marks are dealt with in punctuate.
(defun mark-article (words a-an)
  "Mark the first of WORDS if A-AN says which indefinite article it takes."
  (let ((marker (case a-an (an *a-an-marker*) (a *a-marker*))))
    (if (and marker (stringp (car words)))
	(cons (concatenate 'string marker (car words)) (cdr words))
      words)))

(defun article-mark (word)
  "The article that WORD is marked for: an, a or nil."
  (flet ((marked-p (marker)
	   (and (> (length word) (length marker))
		(string= marker word :end2 (length marker)))))
    (cond ((marked-p *a-an-marker*) 'an)
	  ((marked-p *a-marker*) 'a))))

(defun unmark-article (word)
  (case (article-mark word)
    (an (subseq word (length *a-an-marker*)))
    (a (subseq word (length *a-marker*)))
    (t word)))


;; Compounds and syllables: what the spelling rules need to know about a word.
(defun last-part (word)
  "The part of WORD after the last space or hyphen: sweet potato -> potato."
  (subseq word (1+ (or (position-if #'(lambda (c) (find c " -")) word :from-end t) -1))))

(defun syllables (word)
  "The number of groups of vowel letters in WORD, about the number of its syllables.
   y counts after a consonant, and the u of qu does not count."
  (let ((count 0) (in-vowel nil) (previous #\space))
    (loop for c across word do
	  (let ((v (cond ((char-equal c #\y) (not (or in-vowel (eql previous #\space))))
			 ((char-equal c #\u) (not (char-equal previous #\q)))
			 (t (vowel c)))))
	    (when (and v (not in-vowel)) (incf count))
	    (setf in-vowel v previous c)))
    count))

(defun DOUBLES-FINAL-P (word)
  "Is the last consonant of WORD doubled before -ed, -ing, -er, -est and (z) -es?
   It is after a single vowel letter in a stressed syllable: plan, planned; prefer, preferred, but
   visit, visited. The spelling does not show the stress: words of one syllable have it, and
   the others are in the list *doubling-words* of the lexicon."
  (let* ((part (last-part word))
	 (n (length part))
	 (before (if (> n 2) (char part (- n 3)) #\space)))
    (and (> n 1)
	 (find (char part (1- n)) "bdfgklmnprstvz")
	 (vowel (char part (- n 2)))
	 (or (not (vowel before))
	     (and (> n 3) (string-equal "qu" part :start2 (- n 4) :end2 (- n 2))))	; quit, equip
	 (or (= (syllables part) 1)
	     (lexfetch part 'doubles-final)))))

(defun add-suffix (word suffix)
  "WORD + SUFFIX, with the last consonant doubled if necessary."
  (if (doubles-final-p word)
      (concatenate 'string word (string (last-char word)) suffix)
    (concatenate 'string word suffix)))


(defun MORPH-NUMBER (word number)
  "Adds the plural suffix to word if number is plural
   note that the default is singular."
  (cond ((null number) word)
	((null word) word)
        ((subsume 'plural number)
         (cond ((lexfetch word 'plural))
               ((plural-of-compound word))
               (t (pluralize word))))
        (t word)))


(defun PLURAL-OF-COMPOUND (word)
  "The plural of WORD if its last part has an irregular one, or nil:
   dining room -> nil, square foot -> square feet, policeman -> policemen.
   Names keep their form (the Newmans)."
  (flet ((with-plural-of (part)
	   (concatenate 'string (subseq word 0 (- (length word) (length part)))
			(lexfetch part 'plural))))
    (let* ((last (last-part word))
	   (head (find-if #'(lambda (head)
			      (and (< (length head) (length last))
				   (string= head last :start2 (- (length last) (length head)))))
			  *compound-heads*)))
      (cond ((and (< (length last) (length word))
		  (lexfetch last 'plural)
		  (not (assoc last *pronouns-number* :test #'string=)))	; World War I
	     (with-plural-of last))
	    ((and head (lower-case-p (char last 0))) (with-plural-of head))))))


(defun MORPH-VERB (word ending number person tense)
  "Adds the proper suffix to the verb root taking into account
   ending, number, person, and tense."
  (cond ((eq ending 'root) word)
        ((eq ending 'infinitive) (list "to" word))
        ((equal word "be") (morph-be number person (or ending tense)))
	;; come from, line up: inflect the first word, unless the lexicon has the whole verb
	((and (verb-with-particle-p word) (not (lexfetch word 'past)))
	 (let ((space (position #\space word)))
	   (concatenate 'string
			(morph-verb (subseq word 0 space) ending number person tense)
			(subseq word space))))
        ((eq ending 'present-participle)
         (cond ((lexfetch word 'present-participle))
               (t (form-ing word))))
        ((eq ending 'past-participle)
         (cond ((lexfetch word 'past-participle))
               (t (form-past word))))
        ((lexfetch word (if (and (eq tense 'present)
                            (eq person 'third)
                            (eq number 'singular))
                       'present-third-person-singular
                       tense)))
        ((eq tense 'present) (form-present-verb word number person))
        ((eq tense 'past) (form-past word))
        (t nil)))


(defun VERB-WITH-PARTICLE-P (word)
  "Is WORD a verb followed by a particle or a preposition?"
  (let ((space (position #\space word)))
    (and space
	 (member (subseq word (1+ space) (position #\space word :start (1+ space)))
		 *verb-particles* :test #'string=))))


(defun MORPH-BE (number person tense)
  (case tense
    (present (case number
	       (singular (case person
			   (first "am")
			   (second "are")
			   (third "is")))
	       (t  "are")))
    (past (case number
	    (singular (case person
			(first "was")
			(second "were")
			(third "was")))
	    (t "were")))
    (present-participle "being")
    (past-participle "been")))


(defun FORM-PRESENT-VERB (word number person)
  "Forms the suffix for the present tense of the verb WORD."
  (when word
    (case person
      (first word)
      (second word)
      (third (case number
	       (singular (pluralize word))
	       (plural word)
	       (dual word)
	       (not-one word)
	       (otherwise nil)))
      (otherwise nil))))


(defun ends-with (word ending)
  (let ((start (- (length word) (length ending))))
    (and (>= start 0) (string= ending word :start2 start))))

(defun ends-in-consonant+y (word)
  (let ((n (length word)))
    (and (> n 1) (ends-with word "y")
	 (or (not (vowel (char word (- n 2)))) (ends-with word "quy")))))	; soliloquy

(defun FORM-PAST (word)
  "Form past tense by adding 'ed to word,
  handles duplication of final consonant and special cases. "
  (cond ((ends-with word "e") (concatenate 'string word "d"))
	((ends-in-consonant+y word) (concatenate 'string (butlast-char word) "ied"))
	((ends-with word "ic") (concatenate 'string word "ked"))	; panicked
	(t (add-suffix word "ed"))))


(defun FORM-ING (word)
  "Add 'ing to word dropping final 'e if any,
  handles duplication of final consonant and special cases."
  (cond ((ends-with word "ie")		; die, dying
	 (concatenate 'string (subseq word 0 (- (length word) 2)) "ying"))
	((some #'(lambda (ending) (ends-with word ending)) '("ee" "oe" "ye"))	; agreeing, dyeing
	 (concatenate 'string word "ing"))
	((ends-with word "e") (concatenate 'string (butlast-char word) "ing"))
	((ends-with word "ic") (concatenate 'string word "king"))	; panicking
	(t (add-suffix word "ing"))))


(defun MORPH-DETERMINER (word number)
  "Returns the correct article for the given type.
       DOES NOT CHECK for next word after indefinite - this is
       done in PUNCTUATE, but here just put special mark
       *indefinite-article* to indicate something is to be done."
  (cond ((equal word "a")
         (cond ((subsume 'plural (check-number number)) nil)
	       (t *indefinite-article*)))
        (t word)))


(defun REFLEXIVE-PRONOUN (lex number)
  "The reflexive form of the personal pronoun LEX: herself, yourself, yourselves."
  (cond ((and (equal lex "you") (not (eq number 'singular))) "yourselves")
	((lexfetch lex 'reflexive))
	(t lex)))

(defun MORPH-PRONOUN (lex pronoun-type case gender number
			  distance animate person restrictive)
  "Returns the correct pronoun given the features."
  (cond ((and (stringp lex)
	      (not (string= lex "nil"))
	      (not (string= lex "none"))) lex)
	((or (eq pronoun-type 'personal) (eq pronoun-type 'personal-pronoun))
	 ;; start with "he" then augment by person, then by
	 ;; number, gender and finally by case.
	 (when (eq animate 'no) (setq gender 'neuter))
	 (setq lex "he")
	 (unless (eq person 'third)
	   (setq lex (cond ((lexfetch lex person)) (t lex))))
	 (unless (eq number 'singular)
	   (setq lex (cond ((lexfetch lex (if (subsume 'plural number) 'plural number))) (t lex))))
	 (unless (eq gender 'masculine)
	   (setq lex (cond ((lexfetch lex gender)) (t lex))))
	 (cond ((eq case 'subjective) lex)
	       ((eq case 'reflexive) (reflexive-pronoun lex number))
	       ((lexfetch lex case))
	       (t lex)))
	((or (eq pronoun-type 'demonstrative) (eq pronoun-type 'demonstrative-pronoun))
	 (cond ((subsume 'plural number)
		(if (eq distance 'far) "those" "these"))
	       ((eq distance 'far) "that")
	       (t "this")))
	((or (eq pronoun-type 'relative) (eq pronoun-type 'relative-pronoun))
	 (cond ((and (eq restrictive 'yes)
                     (eq animate 'no)) "that")
	       ((member case '(possessive possessive-determiner)) "whose")
	       ;; animate decides, not the gender: the dog who opened its mouth
	       ((eq animate 'no) "which")
	       ((member case '(objective reflexive)) "whom")
	       (t "who")))
	((or (eq pronoun-type 'question) (eq pronoun-type 'question-pronoun))
	 (cond ((eq restrictive 'yes) "which")
	       ((member case '(possessive possessive-determiner)) "whose")
	       ((eq animate 'no) "what")
	       ;; Peter hurt himself.  Whom did Peter hurt?
	       ((member case '(objective reflexive)) "whom")
	       (t "who")))
	((or (eq pronoun-type 'quantified) (eq pronoun-type 'quantified-pronoun))
	 lex)))


(defun format-ordinal (value)
  ;; Integer to string of the form "nth"
  ;; 1 -> st except for 11
  ;; 2 -> nd except for 12
  ;; 3 -> rd except for 13
  ;; otw th
  (let* ((lasttwo (mod value 100))
	 (lastone (mod value 10))
	 (ext (cond ((member lasttwo '(11 12 13)) "th")
		    ((= lastone 1) "st")
		    ((= lastone 2) "nd")
		    ((= lastone 3) "rd")
		    (t "th"))))
    (format nil "~s~a" value ext)))


;; Worth checking the rules spelled out in http://www.dailywritingtips.com/10-rules-for-writing-numbers-and-numerals/
(defun MORPH-NUMERIC (lex ord-or-card value digit &key prefix units percent format)
  "Return a string given a number - either ordinal or cardinal.
   PREFIX comes before the number ($5) and UNITS after it (5 million).
   PERCENT: 5%, five percent. FORMAT: comma for 12,000, two-digits for 05."
  (let ((number (spell-number lex ord-or-card value digit format)))
    (string-append (if (stringp prefix) prefix "")
		   number
		   (if (stringp units) (string-append " " units) "")
		   (cond ((not percent) "") ((eq digit 'no) " percent") (t "%")))))

(defun SPELL-NUMBER (lex ord-or-card value digit format)
  ;; Lucky common-lisp does all for us!!!
  (cond ((and (stringp lex)
	      (not (numberp value))     ;; if value is given use it
	      (not (string= lex "nil"))
	      (not (string= lex "none"))) lex)
	((integerp value)
	 (case digit
	   (no (case ord-or-card
		 (ordinal (format nil "~:r" value))
		 (cardinal (format nil "~r" value))
		 (t (format nil "~r" value))))
	   (roman (format nil "~@R" value))
	   (t  (case ord-or-card
		 (ordinal (format-ordinal value))
		 (t (format nil (case format (comma "~:d") (two-digits "~2,'0d") (t "~s"))
			    value))))))
	((numberp value)
	 (format nil "~s" value))
	((stringp value) value)
	(t (format nil "<unknown-number: ~s>" value))))


(defun MORPH-FRACTION (lex num den digit)
  "Return a string for a fraction"
  (cond ((and (integerp num) (integerp den))
	 (cond ((= den 1)
		(case digit
		  (no (format nil "~r" num))
		  (roman (format nil "~@R" num))
		  (t (format nil "~s" num))))
	       ((and (= num 1) (= den 2))
		(case digit
		  (no "half")
		  (t "1/2")))
	       ((= den 2)
		(case digit
		  (no (format nil "~r halves" num))
		  (t (format nil "~s/2" num))))
	       (t
		(case digit
		  (no (format nil "~r-~:r~P" num den num))
		  (t (format nil "~s/~s" num den))))))
	((and (stringp lex)
	      (not (string= lex "nil"))
	      (not (string= lex "none"))) lex)
	(t (format nil "~s/~s" num den))))


;;; Morphology for the superlative/comparative inflections
(defun MORPH-ADJ (word superlative comparative polarity inflection)
  (cond ((eq polarity 'positive)
         ;; taller / tallest
         (let ((ending  (if (eq superlative 'no)
                            (if (eq comparative 'no) '() 'comparative)
                            'superlative)))
           (if (or (eq inflection 'no) (null ending)) word
               (cond ((lexfetch word ending))
                     ((eq ending 'superlative) (form-adj word "est"))
                     (t (form-adj word "er"))))))
        ;; as tall as / less tall / more intelligent / most intelligent
        (t word)))
        
(defun INFLECTED-DEGREE-P (word &optional cat)
  "Does WORD take -er and -est (taller, happier, sooner), or more and most (more careful, more slowly)?
   Words of one syllable take the endings, and words of two that end in y and ow (happier, narrower).
   Adverbs in ly (CAT is adv) do not. If both are possible the answer is no (more common).
   Exceptions are in the list *irreg-degrees* of the lexicon."
  (and (stringp word)
       (let ((exception (lexfetch word 'degree))
	     (count (syllables (string-right-trim "e" word))))	; large has one syllable
	 (cond (exception (string= exception "er"))
	       ((lexfetch word 'comparative) t)
	       ((and (eq cat 'adv) (ends-with word "ly")) nil)
	       ((< count 2) t)
	       (t (and (= count 2)
		       (or (ends-in-consonant+y word) (ends-with word "ow"))))))))

(defun FORM-ADJ (word ending)
  "changes in spelling:
   1. final base consonants are doubled when preceding vowel is stressed and
      spelled with a single letter: big-bigger-biggest; sad-sadder-saddest.
   2. bases ending in a consonant+y, final y changed to i
      angry-angrier-angriest.
   3. base ends in a mute -e, dropped before inflectional suffix:
      pure-purer-purest
      free-freer-freest"

  (cond ((ends-with word "e") (concatenate 'string (butlast-char word) ending))
	((ends-in-consonant+y word) (concatenate 'string (butlast-char word) "i" ending))
	(t (add-suffix word ending))))

;; ------------------------------------------------------------
;; List-punctuation
;; ------------------------------------------------------------

(defun list-punctuation (punctuation path lstring)
  "Punctuation is an fd with 6 relevant features: before, after,
       append-before, append-after, join and capitalize.
       The value of both before and after must be a string of
       punctuation. The strings in append-before and append-after are
       joined to the first and to the last word: 90F.  For 's after an s it is
       the apostrophe only: the king of the Netherlands' car.  Ever after an e
       has only one e: wherever, whosever.
       The string in join is put between the words in the place of a space: 5:05.
       Capitalize can be yes or no, or one of the methods of the function
       capitalize: title, every-word, all-words.  Default is no.
       Path is the path from the root of the total fd to punctuation.
       Lstring is a list of string.
       Returns a list of strings with punctuation before and
       after lstring as indicated by punctuation."
  (setq lstring (trim-lstring lstring))
  (cond ((null punctuation) lstring)
	(t
	 (let ((before (incr-gdp 'before punctuation path))
	       (after  (incr-gdp 'after  punctuation path))
	       (append-before (incr-gdp 'append-before punctuation path))
	       (append-after  (incr-gdp 'append-after  punctuation path))
	       (join (incr-gdp 'join punctuation path))
	       (capitalize (incr-gdp 'capitalize punctuation path)))
	   (when (and lstring (stringp join))
	     (setq lstring (list (join-words lstring join))))
	   (when capitalize
	     ;; What depends on the next word is decided before the words change
	     (when (member capitalize '(title every-word all-words))
	       (setq lstring (choose-articles (contract lstring))))
	     (setq lstring (capitalize lstring capitalize)))
	   (let ((first (position-if #'stringp lstring))
		 (last  (position-if #'stringp lstring :from-end t)))
	     (when (and first (stringp append-before))
	       (let ((word (nth first lstring)))
		 (setf (nth first lstring)
		       (car (mark-article (list (string-append append-before (unmark-article word)))
					  (article-mark word))))))
	     (when (and last (stringp append-after))
	       (let ((word (nth last lstring)))
		 (setf (nth last lstring)
		       (string-append word (cond ((and (equal append-after "'s") (ends-with word "s")) "'")
						 ((and (equal append-after "ever") (ends-with word "e")) "ver")
						 (t append-after)))))))
	   (when (stringp before)
	     (setq lstring (cons before lstring)))
	   (when (stringp after)
	     (setq lstring (append lstring (list after))))
	   lstring))))


(defun JOIN-WORDS (words separator)
  "One string with SEPARATOR between the WORDS."
  (let ((strings (remove-if-not #'stringp words)))
    (reduce #'(lambda (a b) (string-append a separator b)) strings)))

(defun trim-lstring (lstring)
  (remove "" lstring :test #'string-equal))

;; ------------------------------------------------------------
;; Pluralize (written by Jay Meyer)
;; ------------------------------------------------------------

(defun PLURALIZE (word-string)
  "Handles word-string ending in ch, sh, o, s, x, y, and z
  as well as regular forms. Also used for the third person of verbs."
  (flet ((ends (&rest endings)
	   (some #'(lambda (ending) (ends-with word-string ending)) endings)))
    (cond ((and (ends "sis") (> (length word-string) 4))	; analysis, crisis
	   (concatenate 'string (subseq word-string 0 (- (length word-string) 2)) "es"))
	  ((ends "z") (add-suffix word-string "es"))		; quizzes, waltzes
	  ((ends "s" "x" "ch" "sh") (concatenate 'string word-string "es"))
	  ((lexfetch (last-part word-string) 'oes) (concatenate 'string word-string "es"))
	  ;; Names keep their y: the Kennedys
	  ((and (ends-in-consonant+y word-string) (lower-case-p (char (last-part word-string) 0)))
	   (concatenate 'string (butlast-char word-string) "ies"))
	  (t (concatenate 'string word-string "s")))))



;; -----------------------------------------------------------------------
(provide "$fug5/linearize2")
;; -----------------------------------------------------------------------
