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
