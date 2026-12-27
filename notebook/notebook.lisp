;;; -*- Mode:Lisp; Syntax:Common-Lisp; Package: FUG5 -*-
;;; -----------------------------------------------------------------------
;;; File:         notebook.lisp
;;; Description:  Lets the Jupyter kernel (surge_kernel.py) talk to FUF/SURGE.
;;;               Reads code as Lisp strings on standard input. After each one,
;;;               writes: output, #\Rs, "ok" or "error", #\Us, result, #\Eot.
;;; Created:      27 Dec 2026
;;; Package:      FUG5
;;; -----------------------------------------------------------------------
;;; Copyright (c) 1987-2027 by Michael Elhadad.
;;; Released under the MIT License. See the file LICENSE.
;;; -----------------------------------------------------------------------

(in-package "FUG5")

(defun notebook-eval (code)
  "Evaluate all forms in the string code. Return the values of the last one."
  (let ((results nil))
    (with-input-from-string (in code)
      (loop for form = (read in nil in)
	    until (eq form in)
	    do (setf results (multiple-value-list (eval form)))))
    results))

(defun notebook-server ()
  (setf *package* (find-package "FUG5"))
  (let* ((in #+win32 sb-sys:*stdin*
	     #-win32 (sb-sys:make-fd-stream 0 :input t :buffering :full
					    :external-format :utf-8))
	 (out #+win32 sb-sys:*stdout*
	      #-win32 (sb-sys:make-fd-stream 1 :output t :buffering :line
					     :external-format :utf-8))
	 (*standard-output* out)
	 (*error-output* out)
	 (*trace-output* out)
	 (*print-pretty* t)
	 (*print-right-margin* 90))
    (loop
     (let ((code (with-standard-io-syntax (read in nil nil)))
	   (status "ok")
	   (result ""))
       (unless (stringp code) (sb-ext:exit :code 0 :abort t))
       (handler-case
	   (let ((values (notebook-eval code)))
	     (when (and values (not (equal values '(nil))))
	       (setf result (format nil "~{~s~^~%~}" values))))
	 (sb-sys:interactive-interrupt ()
	   (setf status "error" result "Interrupted"))
	 (serious-condition (c)
	   (setf status "error"
		 result (format nil "~a: ~a" (type-of c) c))))
       (format out "~c~a~c~a~c" (code-char 30) status (code-char 31)
	       result (code-char 4))
       (finish-output out)))))
