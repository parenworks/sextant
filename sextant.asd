(defsystem "sextant/extensions"
  :description "Sextant extension protocol and shared document and LSP utilities"
  :license "MIT"
  :depends-on ("alexandria" "bordeaux-threads" "cl-ppcre" "babel")
  :serial t
  :components ((:module "src"
                :components ((:file "package")
                             (:file "json")
                             (:file "transport")
                             (:file "document")
                             (:file "extensions")
                             (:file "source")))))

(defsystem "sextant"
  :version "0.4.0"
  :author "Glenn Thompson"
  :license "MIT"
  :description "A Common Lisp Language Server Protocol (LSP) implementation"
  :depends-on ("sextant/extensions" "swank")
  :serial t
  :components ((:module "src"
                :components
                ((:file "source-index")
                 (:file "lisp-introspection")
                 (:file "diagnostics")
                 (:file "handlers")
                 (:file "debugger")
                 (:file "dap-handlers")
                 (:file "dap-server")
                 (:file "server")
                 (:file "main")))))
