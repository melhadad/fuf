(asdf:defsystem #:surge24-test
  :name "Surge 2.4 Tests"
  :author "Michael Elhadad"
  :license "MIT"
  :description "Tests for the SURGE Generation Grammar for English - FUF Platform for Natural Language Generation / Syntactic Realization."
  :depends-on (#:surge24)
  :serial t
  :components (
               (:file "ir")
               (:file "circum")
               (:file "np")
               (:file "np-tests")
               (:file "inputex")
               (:file "t")
               (:file "surge24")
               (:file "new-in-24")
               (:file "fixed-in-24")
               (:file "tpattern")
               (:file "words")
               (:file "test")))

(defmethod asdf:perform :after ((o asdf:load-op)
                           (c (eql (asdf:find-system "surge24-test"))))
  (funcall (read-from-string "fug5::surge-test")))


