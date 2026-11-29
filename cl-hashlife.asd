;; cl-hashlife.asd

(asdf:defsystem #:cl-hashlife
  :description "Describe cl-hashlife here"
  :author "Jeremiah LaRocco <jeremiah_larocco@fastmail.com>"
  :license  "ISC"
  :version "0.0.1"
  :serial t
  :depends-on (

               #:command-line-arguments
               #:uiop
               #:alexandria
               #:str

               #:svg
               #-sbcl #:cl-unicode

               #:ieee-floats
               #:local-time
               #:osicat

               #:bordeaux-threads
               #:lparallel
               #:trivial-main-thread

               )

  :components ((:file "package")
               (:file "input-output")
               (:file "points")
               (:file "manual-memoizer")

               (:file "utilities")
               (:file "hashlife")
               (:file "baseline")
               
               (:file "visualization")
               (:file "main"))

  :in-order-to ((test-op (test-op cl-hashlife.test))))
