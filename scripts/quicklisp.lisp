;;; Keep the build and standalone test images independent of ~/.sbclrc.
(let ((setup (or (sb-ext:posix-getenv "QUICKLISP_SETUP")
                 (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))))
  (handler-case
      (unless (find-package :ql)
        (load setup :verbose nil :print nil)
        (unless (find-package :ql) (error "No Quicklisp package after loading setup.")))
    (error (condition)
      (format *error-output* "Sextant: cannot load Quicklisp at ~A.~%~A~%~
Install Quicklisp (https://www.quicklisp.org/) or set QUICKLISP_SETUP=/absolute/path/to/setup.lisp.~%"
              setup condition)
      (sb-ext:exit :code 1))))
