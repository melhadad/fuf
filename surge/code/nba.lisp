;;; -*- Mode:Lisp; Syntax:Common-Lisp; Package:  -*-
;;; -----------------------------------------------------------------------
;;; File:         nba.lisp
;;; Description:  Part of SURGE proper to the NBA domain
;;; Author:       Jacques Robin
;;; Created:      18 Jan 1993
;;; Modified:      5 Jul 1995 SURGE 2.2 VERSION
;;;               28 Dec 2026 SURGE 2.4 VERSION
;;;                           Utah Jazz, in the singular, needs no determiner
;;; -----------------------------------------------------------------------
;;; FUF - a functional unification-based text generation system. (Ver. 5.4)
;;;
;;; Copyright (c) 1987-2027 by Michael Elhadad.
;;;
;;; Released under the MIT License. See the file LICENSE.
;;; -----------------------------------------------------------------------

(in-package "FUG5")

(def-conj score
  (cat #(under score))
  (win ((cat cardinal) (digit yes)))
  (lose ((cat cardinal) (digit yes)))
  (to ((cat phrase) (lex "-")))
  (pattern (win to lose)))

(def-conj team-name
  (cat #(under team-name))
  (pattern (home franchise))
  (alt (((synt-funct #(under head)))
	((synt-funct none))))
  (alt (((franchise given)
	 (franchise ((cat noun)
		     (number {^2 number})
		     (feature {^2 feature})))
	 ;; Only the plural needs a determiner: the Utah Jazz, but Utah Jazz
	 (alt team-number (:index number)
	   (((number singular))
	    ((number #(under plural))
	     ({^ determiner} any))))
	 (alt (((home given)
		(home ((cat noun))))
	       ((home none)))))
	((franchise none)
	 (home given)
	 (home ((cat noun)
		    (feature {^2 feature}))))))
  )

;; ============================================================
(provide "nba")
;; ============================================================
