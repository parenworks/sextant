(asdf:defsystem "sextant-fluxion"
  :description "Action route intelligence for Fluxion applications"
  :license "MIT"
  :depends-on ("sextant/extensions" "alexandria" "bordeaux-threads" "cl-ppcre")
  :components ((:file "fluxion")))
