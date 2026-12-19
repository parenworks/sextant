(defpackage :sextant-lattice
  (:use :cl :sextant.ext :sextant.source))
(in-package :sextant-lattice)

(defclass lattice (extension) ()
  (:documentation "Navigate local Lattice cells. Hover for inputs, immediate consumers and downstream propagation through computations and explicit propagators."))

(defun operator-p (form name)
  (let* ((op (head form)) (colon (and op (position #\: op :from-end t))))
    (and op (equal name (subseq op (if colon (1+ colon) 0)))
         (or (not colon)
             (member (subseq op 0 colon) '("fluxion.cells" "fluxion.lattice" "fx" "fluxion" "lattice")
                     :test #'equal)))))

(defun bindings (scope)
  (let ((group (argument scope 1)))
    (when group
      (loop for binding in (children group) for init = (argument binding 1)
            when (and (head binding) (or (operator-p init "make-cell")
                                         (operator-p init "make-computed")))
              collect binding))))

(defun list-arguments (node)
  (when (equal (head node) "list") (mapcar #'word (rest (children node)))))

(defun edges (scope text)
  (let ((bindings (bindings scope)) (arcs nil))
    (dolist (form (nodes text))
      (when (and (form-p form) (eq (inside form "let*" "let") scope))
        (cond
          ((operator-p form "cell-value")
           (let ((target (find-if (lambda (b) (and (operator-p (argument b 1) "make-computed")
                                                   (contains-offset-p b (start form)))) bindings)))
             (when target (push (cons (word (argument form 1)) (head target)) arcs))))
          ((operator-p form "make-propagator")
           (dolist (input (list-arguments (option form ":inputs")))
             (dolist (output (list-arguments (option form ":outputs")))
               (push (cons input output) arcs)))))))
    (remove-duplicates arcs :test #'equal)))

(defun downstream (arcs name)
  (let ((pending (list name)) (seen nil))
    (loop while pending for current = (pop pending) do
      (loop for (from . to) in arcs
            when (and (equal current from) (not (member to seen :test #'equal))) do
              (push to pending) (push to seen)))
    (nreverse seen)))

(defmethod at-point ((provider lattice) operation uri text line column)
  (let* ((node (node-at text (line-col-to-offset text line column)))
         (scope (inside node "let*" "let"))
         (name (word node))
         (binding (find name (bindings scope) :key #'head :test #'equal)))
    (when binding
      (case operation
        (:definition (location uri text (argument binding 0)))
        (:references
         (loop for other in (nodes text)
               when (and (equal name (word other)) (eq scope (inside other "let*" "let")))
                 collect (location uri text other)))
        (:hover
         (let ((arcs (edges scope text)))
           (hover "Lattice `~A` (~A)~%~%Inputs: ~{~A~^, ~}~%~%Consumers: ~{~A~^, ~}~%~%Downstream: ~{~A~^, ~}"
                  name (head (argument binding 1))
                  (loop for (from . to) in arcs when (equal to name) collect from)
                  (loop for (from . to) in arcs when (equal from name) collect to)
                  (downstream arcs name))))))))

(defmethod diagnostics ((provider lattice) uri text)
  (loop for scope in (nodes text) when (and (member (head scope) '("let*" "let") :test #'equal)
                                            (closed-p scope) (bindings scope))
        append
          (let ((arcs (edges scope text)))
            (loop for binding in (bindings scope) for name = (head binding)
                  when (member name (downstream arcs name) :test #'equal)
                    collect (issue "Lattice" "feedback-path" text (argument binding 0)
                                   "Possible feedback path through ~A. Check the convergence guard." name)))))

(register-extension "lattice" 'lattice)
