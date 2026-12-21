(require :asdf)
(load "scripts/quicklisp.lisp")

(let ((doctor (equal "doctor" (second sb-ext:*posix-argv*)))
      (output (sb-ext:posix-getenv "OUTPUT")))
  (format t "SBCL ~A, ASDF ~A, Quicklisp loaded.~%" (lisp-implementation-version) (asdf:asdf-version))
  (push (truename "./") asdf:*central-registry*)
  (handler-case
      (progn
        (ql:quickload :sextant :silent t)
        (unless (equal (truename "sextant.asd") (truename (asdf:system-source-file :sextant)))
          (error "ASDF selected a different Sextant checkout.")))
    (error (condition)
      (format *error-output* "Sextant: could not load the core systems: ~A~%~
Check the Quicklisp distribution and dependency downloads. No framework projects are required.~%"
              condition)
      (sb-ext:exit :code 1)))
  (format t "Sextant ~A: core systems loaded.~%" (asdf:component-version (asdf:find-system :sextant)))
  (if doctor
      (format t "Ready to build. Run make build, then make demo (Python 3 and timeout).~%")
      (handler-case
          (sb-ext:save-lisp-and-die output :toplevel (symbol-function (find-symbol "MAIN" :sextant))
                                   :executable t :save-runtime-options t :compression t)
        (error (condition)
          (format *error-output* "Sextant: cannot write ~A: ~A~%" output condition)
          (sb-ext:exit :code 1)))))
