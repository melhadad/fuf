;; Builds the standalone "surge" program in the current folder:
;; SBCL + FUF 5.4 + SURGE 2.4 + the SURGE test inputs + the notebook support.
;;   sbcl --non-interactive --no-userinit --load tools/build.lisp
;; Set BUILD_DATE to choose the date shown in the welcome message.
(require :asdf)
(defvar cl-user::*root* (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*)))
(asdf:initialize-source-registry
 `(:source-registry (:tree ,cl-user::*root*) :ignore-inherited-configuration))
(asdf:load-system :surge24-test)
(load (merge-pathnames "notebook/notebook.lisp" cl-user::*root*))
(in-package :fug5)
(trace-off)
;; Keep compiler remarks about the user's input out of the results
(proclaim '(sb-ext:muffle-conditions style-warning sb-ext:compiler-note))
(asdf:clear-configuration)
(defvar *build-date* (or (uiop:getenv "BUILD_DATE") "locally"))
(push (lambda ()
        (setf *package* (find-package "FUG5"))
        (when (interactive-stream-p sb-sys:*stdin*)
          (format t "FUF 5.4 and SURGE 2.4, copyright 1987-2027 Michael Elhadad.~%~
                     Built ~a with SBCL ~a.~%~
                     Try (test :item 't1). To leave, enter (sb-ext:exit).~2%"
                  *build-date* (lisp-implementation-version))))
      sb-ext:*init-hooks*)
(sb-ext:save-lisp-and-die #+win32 "surge.exe" #-win32 "surge" :executable t)
