(asdf:defsystem "sextant-lattice"
  :description "Static Lattice dependency graph navigation"
  :license "MIT"
  :depends-on ("sextant/extensions")
  :components ((:file "lattice")))

(asdf:defsystem "sextant-lattice/runtime"
  :depends-on ("sextant/runtime" "fluxion/lattice")
  :components ((:file "runtime")))
