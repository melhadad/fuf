;;; -*- Mode:Lisp; Syntax:Common-Lisp; Package:FUG5 -*-
;;; -----------------------------------------------------------------------
;;; File:         fug54.l
;;; Description:  System definition for FUG (Functional Unifier) with UNDO
;;; Author:       Michael Elhadad
;;; Created:      05-Aug-88
;;; Modified:     13 Nov 89
;;;               31 Jan 90
;;;               30-Apr-90 - Defined *special-attributes*
;;;                         - Put all exports here
;;;               20 Feb 91 - added export for path functions
;;;               28 Jul 91 - update to FUG5 started
;;;               01 Jun 93 - added file findcset
;;;               06 Jun 93 - added path-value and set-path-value
;;;               09 Jun 93 - added ^~ notation.
;;;               04 Jan 94 - added fd-to-graph to package.
;;;               30 May 94 - added relocater to cset's definition.
;;;               08 May 95 - added make-load-form
;;;                           (Murugan Kannan <kannan@steve.iit.edu>)
;;;               01 Dec 95 - load linearize2 (with HTML support)
;;;               08 Jul 14 - added test3, get-test-result, uni-fd-string
;;;               28 Dec 26 - export store-adjs, store-articles, store-degrees,
;;;                           store-words
;;; Package:      FUG5
;;; -----------------------------------------------------------------------
;;;
;;; FUF - a functional unification-based text generation system. (Ver. 5.4)
;;;
;;; Copyright (c) 1987-2027 by Michael Elhadad.
;;;
;;; Released under the MIT License. See the file LICENSE.
;;; -----------------------------------------------------------------------

(defpackage "FUG5"
  (:use "COMMON-LISP")
  (:export ;; variables
   *agenda-policy*
   *all-trace-off*
   *all-trace-on*
   *any-at-unification*
   *cat-attribute*
   *check-ambiguities*
   *cset*
   *cset-attribute*
   *default-external-function*
   *dictionary*
   *disjunctive-attributes*
   *formality*
   *input*
   *lexical-categories*
   *special-attributes*
   *top*
   *trace-determine*
   *trace-marker*
   *typed-features*
   *u-grammar*
   *use-given*
   *use-wait*
   *warn-type-redefinition*

   ;; functions
   all-tracing-flags
   avg-complexity
   call-linearizer
   categories-not-unified
   check-cset
   clean-fd
   clear-bk-class
   clear-grammar
   clear-tests
   complexity
   control-demo
   def-alt
   def-conj
   def-grammar
   def-test
   define-bk-class
   define-feature-type
   define-procedural-type
   disabled-tracing-flags
   do-tenses
   draw-grammar
   draw-types
   draw-test
   enabled-tracing-flags
   external
   fd-p
   fd-sem
   fd-syntax
   fd-to-graph
   FD-to-list
   FD-to-prolog
   filter-flags
   filter-nils
   filter-nones
   fset
   fuf-postscript
   gdp
   gdpp
   get-test
   get-test-result
   grammar-p
   hyper-trace-category
   insert-fd
   internal-trace-off
   internal-trace-on
   lexfetch
   lexstore
   list-cats
   list-to-FD
   normalize-fd
   path-car
   path-cdr
   path-cons
   path-butlast
   path-last
   path-append
   path-push
   path-pop
   path-extend
   path-null
   path-equal
   path-value
   redraw-test
   register-categories-not-unified
   register-category-not-unified
   relativize-fd
   relocate
   reset-procedural-type
   reset-procedural-types
   reset-typed-features
   set-path-value
   store-adjs
   store-articles
   store-degrees
   store-plurals
   store-verbs
   store-words
   subtype
   subsume
   sunder
   top-fd-to-list
   top-gdp
   top-gdpp
   trace-alts
   trace-bp
   trace-bk-class
   trace-category
   trace-cset
   trace-disable
   trace-disable-all
   trace-disable-alt
   trace-disable-match
   trace-enable
   trace-enable-all
   trace-enable-alt
   trace-enable-match
   trace-level
   trace-off
   trace-on
   trace-wait
   types-postscript
   u
   u-exhaust
   u-exhaust-top
   u-rel
   under
   uni
   uni-fd
   uni-num
   uni-string
   uni-fd-string
   unif
   unify-cset
   unregister-category-not-unified
   test
   test3
   test-with

   ;; symbols explicitly used in the code
   ;; (used with quote). Don't import them if already exist.
   ==
   ===
   ;; * already exists in LISP
   ;; trace already exists in USER
   \@
   ^
   ^~
   %TRACE-OFF%
   %TRACE-ON%
   %BREAK%
   *done*
   a-an
   adj
   adv
   after
   alt
   an
   animate
   any
   article
   before
   capitalize
   cardinal
   case
   cat
   conj
   consonant
   control
   cset
   demo-message
   demonstrative
   det
   determiner
   digit
   distance
   dots
   dual
   ending
   far
   feature
   feminine
   first
   gap
   gender
   given
   index
   infinitive
   interrogative
   lex
   masculine
   mergeable
   modal
   mood
   near
   neuter
   night
   no
   none
   not-one
   noun
   number
   objective
   opt
   ordinal
   past
   past-participle
   pattern
   person
   personal
   phrase
   plural
   possessive
   possessive-determiner
   pound
   prep
   present
   present-participle
   present-third-person-singular
   pronoun
   pronoun-type
   punctuation
   quantified
   question
   ralt
   reflexive
   relative
   relpro
   roman
   root
   second
   since
   singular
   subjective
   tense
   test
   third
   value
   verb
   yes
   ))

(in-package "FUG5")
(format t "Loading system FUG5...~%")
(setf *print-array* t)  ;; for external

(defun pwd ()
  "Current directory in string form"
  (namestring *default-pathname-defaults*))

(defun cd (stringname)
  "Change directory - given in string form"
  (setf *default-pathname-defaults* (pathname stringname)))

(defun compile-fug5 ()
  "Compile all files required by system fug5"
  (let ((cur *default-pathname-defaults*))
    (proclaim '(optimize (compilation-speed 0) (speed 3) (safety 0) (debug 0)))
    (cd *fuf-src-dir*)
    (load "macros.lisp")
    (compile-file "vars.lisp")
    (compile-file "define.lisp")
    (compile-file "trace.lisp")
    (compile-file "generator.lisp")
    (compile-file "backtrack.lisp")
    (compile-file "external.lisp")
    (compile-file "fd-to-graph.lisp")
    (compile-file "determine.lisp")
    (compile-file "path.lisp")
    (compile-file "ignore.lisp")
    (compile-file "wait.lisp")
    (compile-file "alt.lisp")
    (compile-file "ralt.lisp")
    (compile-file "fset.lisp")
    (compile-file "control.lisp")
    (compile-file "type.lisp")
    (compile-file "pattern.lisp")
    (compile-file "findcset.lisp")
    (compile-file "graph.lisp")
    (compile-file "top.lisp")
    (compile-file "lexicon.lisp")
    (compile-file "linearize3.lisp")
    (compile-file "checker.lisp")
    (compile-file "complexity.lisp")
    (compile-file "fdlist.lisp")
    (compile-file "continue.lisp")
    (compile-file "test.lisp")
    (compile-file "psgraph.lisp")
    (cd cur)))

(defun reload-fug5 ()
  "Reload all files of system in right order"
  (let ((cur *default-pathname-defaults*))
    (cd *fuf-src-dir*)
    (load "macros.lisp")
    (load "vars")
    (load "define")
    (load "generator")
    (load "trace")
    (load "backtrack")
    (load "external")
    (load "path")
    (load "fd-to-graph")
    (load "determine")
    (load "lexicon")
    (load "linearize3")
    (load "pattern")
    (load "ignore")
    (load "wait")
    (load "alt")
    (load "ralt")
    (load "fset")
    (load "control")
    (load "type")
    (load "findcset")
    (load "graph")
    (load "top")
    (load "complexity")
    (load "fdlist")
    (load "continue")
    (load "checker")
    (load "test")
    (cd cur)))

(defun reload-fug5-src ()
  "Reload all files of system in right order"
  (let ((cur *default-pathname-defaults*))
    (cd *fuf-src-dir*)
    (load "macros.lisp")
    (load "vars.lisp")
    (load "define.lisp")
    (load "generator.lisp")
    (load "trace.lisp")
    (load "backtrack.lisp")
    (load "external.lisp")
    (load "path.lisp")
    (load "fd-to-graph.lisp")
    (load "determine.lisp")
    (load "lexicon.lisp")
    (load "linearize3.lisp")
    (load "pattern.lisp")
    (load "ignore.lisp")
    (load "wait.lisp")
    (load "alt.lisp")
    (load "ralt.lisp")
    (load "fset.lisp")
    (load "control.lisp")
    (load "type.lisp")
    (load "findcset.lisp")
    (load "graph.lisp")
    (load "top.lisp")
    (load "complexity.lisp")
    (load "fdlist.lisp")
    (load "continue.lisp")
    (load "checker.lisp")
    (load "test.lisp")
    (cd cur)))

(defun license ()
  (format t "~a" "
MIT License

Copyright (c) 1987-2027 Michael Elhadad

Permission is hereby granted, free of charge, to any person obtaining a copy
of this software and associated documentation files (the \"Software\"), to deal
in the Software without restriction, including without limitation the rights
to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
copies of the Software, and to permit persons to whom the Software is
furnished to do so, subject to the following conditions:

The above copyright notice and this permission notice shall be included in all
copies or substantial portions of the Software.

THE SOFTWARE IS PROVIDED \"AS IS\", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
SOFTWARE.
")
  (values))

(defun warranty ()
  (license))


(format t
    "
    FUF Version 5.4, Copyright (C) 1987-2027 Michael Elhadad.
    Released under the MIT License, without warranty.
    For the terms, type (fug5::license).

")

(provide "$fug5/fug5")
