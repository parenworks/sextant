(in-package :sextant)

(defvar *inspectors* nil)

(defun sextant.runtime:register-inspector (name function)
  "Register a trusted view. Return an alist of labels and raw values or NIL."
  (setf (assoc-value *inspectors* name :test #'equal) function))

(defgeneric sextant.runtime:inspect-fields (object)
  (:documentation "Return named children of OBJECT. Never evaluate source expressions.")
  (:method (object)
    (loop for slot in (sb-mop:class-slots (class-of object))
          for name = (sb-mop:slot-definition-name slot)
          when (slot-boundp object name)
            collect (cons (symbol-name name) (slot-value object name))))
  (:method ((object cons))
    (list (cons "CAR" (car object)) (cons "CDR" (cdr object)))))

(defun debug-type (value)
  (let ((*print-length* 5) (*print-level* 3) (*print-pretty* nil))
    (princ-to-string (type-of value))))

(defun value-preview (value)
  ;; No arbitrary user PRINT-OBJECT calls while the application may hold locks.
  (typecase value
    (string (format nil "~S~A" (subseq value 0 (min 160 (length value)))
                    (if (> (length value) 160) "..." "")))
    (integer (if (> (integer-length value) 512) (format nil "<~D bits>" (integer-length value))
                 (princ-to-string value)))
    ((or number symbol character) (prin1-to-string value))
    (hash-table (format nil "#<HASH-TABLE ~D entries>" (hash-table-count value)))
    (array (format nil "#<ARRAY ~S>" (array-dimensions value)))
    (cons "(...)")
    (t (format nil "#<~A>" (debug-type value)))))

(defun condition-summary (condition)
  (typecase condition
    (type-error (format nil "~A: ~A is not of type ~A" (debug-type condition)
                        (value-preview (type-error-datum condition))
                        (type-error-expected-type condition)))
    (t (let ((*print-level* 3) (*print-length* 6) (*print-circle* t))
         (or (ignore-errors (princ-to-string condition)) (debug-type condition))))))

(defconstant +max-stop-handles+ 4096)

(defun object-handle (stop object &optional preview-only)
  (or (gethash object (suspension-identities stop))
      (when (>= (hash-table-count (suspension-objects stop)) +max-stop-handles+)
        ;; Never evict an ID the editor may still be using at this stop.
        (if preview-only 0 (error "Live object limit reached for this suspension")))
      (let ((id (handle-id)))
        (bt:with-lock-held (*debug-lock*)
          (unless (eq stop (gethash (suspension-id stop) *stops*))
            (error "Expired suspension"))
          (setf (gethash id *owners*) stop))
        (setf (gethash id (suspension-objects stop)) object
              (gethash object (suspension-identities stop)) id))))

(defun expandable-p (object)
  (typecase object
    (string nil)
    (array (plusp (array-total-size object)))
    (hash-table (plusp (hash-table-count object)))
    ((or cons standard-object structure-object condition) t)))

(defun variable-entry (stop name value)
  (let* ((expandable (expandable-p value))
         (ref (if expandable (object-handle stop value t) 0))
         (preview (value-preview value))
         (entry (make-json-object
                 "name" name "value" (if (and expandable (zerop ref))
                                         (concatenate 'string preview " [handle limit]") preview)
                 "type" (debug-type value) "variablesReference" ref)))
    (when (and (plusp ref) (arrayp value))
      (push (cons "indexedVariables" (array-total-size value)) entry))
    entry))

(defun frame-bindings (frame)
  (unless (live-frame-raw frame) (return-from frame-bindings (live-frame-arguments frame)))
  (let* ((raw (live-frame-raw frame))
         (location (sb-di:frame-code-location raw))
         (bindings nil))
    (sb-di:do-debug-fun-vars (var (sb-di:frame-debug-fun raw))
      (ignore-errors
        (when (eq :valid (sb-di:debug-var-validity var location))
          (let ((symbol (sb-di:debug-var-symbol var)))
            (when (and symbol (symbol-package symbol))
              (push (cons (symbol-name symbol) (sb-di:debug-var-value var raw)) bindings))))))
    (nreverse bindings)))

(defun get-live-frame (stop id)
  (or (find id (suspension-frames stop) :key #'live-frame-id)
      (error "Invalid frame ~A" id)))

(defun frame-scopes (stop id)
  (let ((frame (get-live-frame stop id)) (condition (suspension-condition stop)))
    (make-json-object
     "scopes"
     (cons (make-json-object "name" "Locals" "presentationHint" "locals"
                             "expensive" :false "variablesReference" (object-handle stop frame))
           (when condition
             (list (make-json-object "name" "Condition" "expensive" :false
                                     "variablesReference" (object-handle stop condition))))))))

(defun named-fields (object)
  (cond ((live-frame-p object) (frame-bindings object))
        ((typep object 'type-error)
         (list (cons "Datum" (type-error-datum object))
               (cons "Expected type" (type-error-expected-type object))))
        ((typep object 'unbound-slot)
         (list (cons "Slot" (cell-error-name object))
               (cons "Instance" (unbound-slot-instance object))))
        ((typep object 'unbound-variable)
         (list (cons "Variable" (cell-error-name object))))
        ((typep object 'undefined-function)
         (list (cons "Function" (cell-error-name object))))
        ((typep object 'arithmetic-error)
         (list (cons "Operation" (arithmetic-error-operation object))
               (cons "Operands" (arithmetic-error-operands object))))
        ((typep object 'file-error)
         (list (cons "Pathname" (file-error-pathname object))))
        (t (or (loop for (name . fn) in *inspectors*
                     thereis (handler-case (funcall fn object)
                               (error (e) (lsp-log "Inspector ~A failed: ~A" name e) nil)))
               (sextant.runtime:inspect-fields object)))))

(defun variables-page (stop args)
  (let* ((ref (json-get args "variablesReference"))
         (object (or (gethash ref (suspension-objects stop)) (error "Unknown object")))
         (start (max 0 (or (json-get args "start") 0)))
         (count (or (json-get args "count") 0))
         (end (+ start (if (plusp count) (min count 256) 256)))
         (filter (json-get args "filter")))
    (flet ((entry (name value) (variable-entry stop name value)))
      (make-json-object
       "variables"
       (or (cond
             ((arrayp object)
              (unless (equal filter "named")
                (loop for i from start below (min end (array-total-size object))
                      collect (entry (format nil "[~D]" i) (row-major-aref object i)))))
             ((equal filter "indexed") nil)
             ((hash-table-p object)
              (loop for key being the hash-keys of object using (hash-value value)
                    for i from 0 below end when (>= i start)
                      collect (entry (value-preview key) value)))
             (t (loop for (name . value) in (named-fields object)
                      for i from 0 below end when (>= i start) collect (entry name value))))
           (json-empty-array))))))

(defun local-value (frame name)
  (let ((matches (remove-if-not (lambda (pair) (string-equal name (car pair)))
                                (frame-bindings frame))))
    (unless (= 1 (length matches)) (error "Unavailable or ambiguous local: ~A" name))
    (cdar matches)))

(defun evaluate-in-stop (stop frame args)
  (let* ((expr (json-get args "expression"))
         (name (frame-function-name frame))
         (*package* (or (and name (symbolp name) (symbol-package name)) *package*))
         (*read-eval* nil)
         (value (if (and (live-frame-raw frame) (equal (json-get args "context") "repl"))
                    (sb-di:eval-in-frame (live-frame-raw frame) (read-from-string expr))
                    (local-value frame expr))))
    (make-json-object "result" (value-preview value) "type" (debug-type value)
                      "variablesReference" (if (expandable-p value) (object-handle stop value) 0))))
