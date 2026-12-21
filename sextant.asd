(defsystem "sextant/extensions"
  :description "Sextant extension protocol and shared document and LSP utilities"
  :license "MIT"
  :depends-on ("alexandria" "bordeaux-threads" "cl-ppcre" "babel")
  :components ((:module "src"
                :serial t
                :components ((:file "package")
                             (:file "json")
                             (:file "transport")
                             (:file "document")
                             (:file "extensions")
                             (:file "source")))))

(defsystem "sextant/runtime"
  :description "Opt-in SBCL debug adapter for applications, independent of the LSP loop"
  :depends-on ("sextant/extensions" "sb-introspect" "sb-bsd-sockets" "sb-concurrency" "sb-posix")
  :components ((:module "src"
                :serial t
                :components ((:file "source-index")
                             (:file "lisp-introspection")
                             (:file "debugger")
                             (:file "inspection")
                             (:file "trace")
                             (:file "debug-source")
                             (:file "dap-handlers")
                             (:file "dap-server")))))

(defsystem "sextant"
  :version "0.5.0"
  :author "Glenn Thompson"
  :license "MIT"
  :description "Editor-independent Common Lisp language intelligence, SBCL debugging and live inspection"
  :depends-on ("sextant/runtime")
  :components ((:module "src"
                :serial t
                :components
                ((:file "diagnostics")
                 (:file "handlers")
                 (:file "server")
                 (:file "main")))))
