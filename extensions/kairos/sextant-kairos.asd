(asdf:defsystem "sextant-kairos"
  :description "Static variable checks for literal Kairos Datalog queries"
  :license "MIT"
  :depends-on ("sextant/extensions")
  :components ((:file "kairos")))

(asdf:defsystem "sextant-kairos/runtime"
  :depends-on ("sextant/runtime" "kairos")
  :components ((:file "runtime")))
