(defpackage lc-sys
  (:use :cl :cl-user :asdf))

(in-package :lc-sys)

(defsystem :lazy-cons
  :version "0.1"
  :author "Dan Miller <danielcliffordmiller@gmail.com"
  :depends-on (:alexandria)
  :components ((:file "lazy-cons")))
