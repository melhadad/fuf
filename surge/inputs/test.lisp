;;; -*- Mode:Lisp; Syntax:Common-Lisp; -*-
;;; ------------------------------------------------------------
;;; File        : TESTS.LISP
;;; Description : Run all tests in Surge
;;; Author      : Michael Elhadad 
;;; Created     : Jul 14 2011
;;; Modified    : 28 Dec 2026 added test-words
;;; Language    : Common Lisp
;;; ------------------------------------------------------------

(in-package "FUG5")

(defun surge-test ()
  (trace-off)
  (test)
  (test-words))
