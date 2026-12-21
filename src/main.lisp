(in-package :sextant)

;;; ============================================================
;;; Entry Point
;;; ============================================================

(defun load-extension-system (file)
  ;; Only the server launcher supplies executable paths, never an LSP message.
  (unless (and file (uiop:absolute-pathname-p file)
               (equal (pathname-type file) "asd") (not (wild-pathname-p file)))
    (error "Expected --module /absolute/path/to/system.asd, got ~S" file))
  (let* ((*standard-output* *error-output*)
         (*compile-verbose* nil)
         (*load-verbose* nil)
         (path (truename file))
         (name (pathname-name path))
         ;; Prefer this installation over another checkout in the source registry.
         (asdf:*central-registry* (cons (uiop:pathname-directory-pathname path)
                                        asdf:*central-registry*)))
    (asdf:load-asd path :name name)
    (unless (equal path (truename (asdf:system-source-file (asdf:find-system name))))
      (error "System ~A did not resolve to ~A" name path))
    (asdf:load-system name)))

(defun main ()
  "Entry point for the Sextant LSP server."
  ;; SBCL recreates stdio after restoring an image. Do not reuse streams
  ;; captured by the build script, including from the diagnostics worker.
  (setf *lsp-input* *standard-input* *lsp-output* *standard-output*)
  (let ((args (uiop:command-line-arguments))
        (log-file (or (uiop:getenv "SEXTANT_LOG") "/tmp/sextant.log"))
        (dap-port nil)
        (dap-only nil)
        (runtime nil)
        (list-p nil))
    (handler-case
        (progn
          ;; Keep the embedded API usable even when the build checkout is absent.
          (asdf:clear-configuration)
          (setf asdf:*central-registry* nil)
          (dolist (name '("asdf" "sextant/extensions" "sextant/runtime" "alexandria"
                          "bordeaux-threads" "cl-ppcre" "babel"))
            (asdf:register-immutable-system name))
          (loop while args for arg = (pop args) do
            (cond ((equal arg "--module") (load-extension-system (pop args)))
                  ((equal arg "--list-extensions") (setf list-p t))
                  ((equal arg "--no-dap") (setf dap-port nil))
                  ((equal arg "--dap") (setf dap-only t))
                  ((equal arg "--dap-port") (setf dap-port (parse-integer (pop args))))
                  ((equal arg "--connect-runtime") (setf runtime (or (pop args) (error "Missing socket"))))
                  ((equal arg "--no-compile") (setf *compile-diagnostics* nil))
                  ((equal arg "--stdio"))
                  ((equal arg "--version")
                   (format t "Sextant ~A (SBCL ~A)~%" *sextant-version* (lisp-implementation-version))
                   (return-from main))
                  ((equal arg "--help")
                   (format t "Sextant ~A - Common Lisp language server and debugger~%~
Usage: sextant [--stdio | --dap | --connect-runtime SOCKET] [options]~%~
  --stdio                 Serve LSP on standard input and output (default)~%~
  --dap                   Serve the debug adapter on standard input and output~%~
  --connect-runtime PATH  Bridge DAP to an application's private socket~%~
  --no-compile            Disable automatic buffer compilation~%~
  --module /path/file.asd Load a trusted provider (repeatable)~%~
  --list-extensions       List registered providers and exit (empty for core)~%~
  --dap-port N            Enable the optional loopback debugger alongside LSP~%~
  --no-dap                Disable the loopback listener (default)~%~
  --version               Show Sextant and SBCL versions~%~
For a terminal walkthrough run make demo from the Sextant source directory.~%"
                           *sextant-version*)
                   (return-from main))
                  (t (error "Unknown option ~A (see --help)" arg)))))
      (error (e)
        (format *error-output* "Sextant: ~A~%" e)
        (uiop:quit 2)))
    (cond (list-p (format t "~{~A~%~}" (sextant.ext:registered-extensions)))
          (runtime (bridge-runtime runtime))
          (dap-only (serve-dap *standard-input* *standard-output*))
          (t (start-server :log-file log-file :dap-port dap-port)))))
