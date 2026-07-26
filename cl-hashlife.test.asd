;; Copyright (c) 2026 Jeremiah LaRocco <jeremiah_larocco@fastmail.com>

(in-package :cl-user)
(defpackage :cl-hashlife.test-asd
  (:use :cl :asdf))
(in-package :cl-hashlife.test-asd)

(asdf:defsystem #:cl-hashlife.test
  :description "Test cl-hashlife"
  :author "Jeremiah LaRocco <jeremiah_larocco@fastmail.com>"
  :license "ISC"
  :version "0.0.1"
  :serial t
  :depends-on (:cl-hashlife
               :fiveam)

  :components ((:module "t"
                :components (
                             (:file "package")
                             (:file "test-readers")
                             (:file "test-writers")
                             (:file "test-hashlife")
                             )))
  :perform
  (test-op :after (op c)
           (asdf::symbol-call :5am '#:run! :cl-hashlife-hashlife)
           (asdf::symbol-call :5am '#:run! :cl-hashlife-readers)
           (asdf::symbol-call :5am '#:run! :cl-hashlife-writers)
           ))
