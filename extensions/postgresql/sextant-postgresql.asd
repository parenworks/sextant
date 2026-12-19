(asdf:defsystem "sextant-postgresql"
  :description "Offline PostgreSQL completion and relation lookup"
  :license "MIT"
  :depends-on ("sextant/extensions" "cl-ppcre")
  :components ((:file "postgresql")))
