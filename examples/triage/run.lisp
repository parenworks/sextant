;;;; Run in a fresh SBCL process, not in a production image.
(in-package #:cl-user)

(defparameter *triage-dir* (uiop:pathname-directory-pathname *load-truename*))
(defparameter *debug-triage* (member "--debug" (uiop:command-line-arguments) :test #'equal))
(defparameter *defer-triage* (member "--async" (uiop:command-line-arguments) :test #'equal))

(let ((*standard-output* *error-output*))
  (dolist (dir '("../../" "../../extensions/fluxion/" "../../extensions/lattice/"))
    (push (truename (merge-pathnames dir *triage-dir*)) asdf:*central-registry*))
  (ql:quickload '(:sextant-fluxion/runtime :sextant-lattice/runtime) :silent t)
  (load (merge-pathnames "score.lisp" *triage-dir*))
  (load (merge-pathnames "board.lisp" *triage-dir*))
  (load (merge-pathnames "effects.lisp" *triage-dir*)))

(let ((board (make-instance 'triage::triage-board))
      (importer (if *defer-triage* #'triage::deferred-import #'triage::import-project)))
  (triage::import-project board :high)
  (if *debug-triage*
      (unwind-protect
           (progn
             (format t "Socket: ~A~%Attach, then press Return to import :URGENT.~%"
                     (sextant.runtime:start))
             (finish-output)
             (read-line)
             (unless (sextant.runtime:attached-p) (error "No debugger attached"))
             (sextant.runtime:with-debugging
               (funcall importer board :urgent)))
        (sextant.runtime:stop))
      (funcall importer board :critical)))
