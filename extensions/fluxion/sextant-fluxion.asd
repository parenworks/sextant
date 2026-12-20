(asdf:defsystem "sextant-fluxion"
  :description "Action route intelligence for Fluxion applications"
  :license "MIT"
  :depends-on ("sextant/extensions" "alexandria" "bordeaux-threads" "cl-ppcre")
  :components ((:file "fluxion")))

(asdf:defsystem "sextant-fluxion/runtime"
  :depends-on ("sextant/runtime" "fluxion/core")
  :components ((:file "runtime")))
