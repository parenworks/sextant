(defpackage :sextant
  (:use :cl :alexandria)
  (:intern #:make-json-object #:json-get #:json-empty-array #:line-col-to-offset
           #:offset-to-line-col #:symbol-at-position #:lsp-log)
  (:export #:main
           #:start-server))

(defpackage :sextant.extensions
  (:nicknames :sextant.ext)
  (:use :cl)
  (:import-from :sextant #:make-json-object #:json-get #:json-empty-array
                #:line-col-to-offset #:offset-to-line-col #:symbol-at-position
                #:lsp-log)
  (:export #:extension #:register-extension #:registered-extensions
           #:start-extension #:stop-extension #:update-document
           #:completion-triggers #:at-point #:diagnostics #:code-actions
           #:make-json-object #:json-get #:json-empty-array #:make-range #:next-token
           #:line-col-to-offset #:offset-to-line-col #:symbol-at-position
           #:lsp-log))

(defpackage :sextant.source
  (:use :cl :sextant.ext)
  (:export #:nodes #:node-at #:form-p #:closed-p #:children #:parent
           #:start #:end #:word #:literal #:head #:argument #:option #:inside
           #:package-at #:enclosing-form
           #:span #:location #:hover #:choices #:issue #:contains-offset-p
           #:indexed-extension #:index-document #:workspace-records))

(defpackage :sextant.runtime
  (:use :cl)
  (:export #:start #:stop #:with-debugging #:pause #:attached-p
           #:with-trace-request #:capture-trace-context #:with-trace-context #:trace-callback
           #:inspect-fields #:register-inspector #:register-binding-form))
