(in-package :sextant)

;;; Public records are text and numbers. Weak witnesses allow EQ comparisons
;;; without keeping application graphs alive or exposing historical DAP handles.
(defstruct trace-record event witnesses)

(defun monotonic-us ()
  ;; Linux SBCL normally uses CLOCK_MONOTONIC_COARSE for GET-INTERNAL-REAL-TIME.
  #+linux
  (multiple-value-bind (seconds nanos) (sb-unix:clock-gettime sb-unix:clock-monotonic)
    (+ (* seconds 1000000) (floor nanos 1000)))
  #-linux
  (floor (* 1000000 (get-internal-real-time)) internal-time-units-per-second))

(defstruct trace-log
  (lock (bt:make-lock "sextant-trace"))
  (generation (gensym "TRACE"))
  (events (make-array 256 :initial-element nil))
  (origin (monotonic-us)) (cursor 0) (next-call 0) functions)

(defvar *trace-log* nil)
(defvar *parent-call* nil)
(defvar *tracing-internal* nil)

;; A delayed callback must not keep the recording, live frame or thread alive.
(defstruct trace-context
  (generation nil :read-only t) (request nil :read-only t)
  (parent nil :read-only t) (captured-us nil :read-only t)
  (boundary nil :read-only t))

(defvar *trace-context* nil)
(defvar *handoff-delay-us* nil)

(defun trace-request-id (log)
  (when (and log *trace-context*
             (eq (trace-log-generation log) (trace-context-generation *trace-context*)))
    (trace-context-request *trace-context*)))

(defun new-trace-request ()
  (let ((log *trace-log*))
    (when log
      (make-trace-context :generation (trace-log-generation log) :request (handle-id)))))

(defmacro sextant.runtime:with-trace-request (() &body body)
  "Give BODY a fresh logical request when tracing is enabled, even on a reused worker."
  `(let ((*trace-context* (new-trace-request)) (*parent-call* nil) (*handoff-delay-us* nil))
     ,@body))

(defun trace-parent (log)
  (cond ((eq log (car *parent-call*)) (cdr *parent-call*))
        ((trace-request-id log) (trace-context-parent *trace-context*))))

(defun sextant.runtime:capture-trace-context (&key boundary)
  "Capture the current request and nearest traced caller. BOUNDARY is a static adapter label."
  (let* ((log *trace-log*) (request (trace-request-id log)))
    (when request
      (when boundary
        (unless (and (stringp boundary) (<= 1 (length boundary) 48)
                     (every (lambda (c) (or (alphanumericp c) (find c "._-"))) boundary))
          (error "Expected a short framework boundary name")))
      (make-trace-context :generation (trace-log-generation log) :request request
                          :parent (trace-parent log) :captured-us (monotonic-us)
                          :boundary (when boundary (copy-seq boundary))))))

(defmacro sextant.runtime:with-trace-context ((context) &body body)
  "Run a callback with CONTEXT. A missing or expired token cannot inherit another request."
  `(let* ((*trace-context* ,context) (*parent-call* nil)
          ;; Measure at callback entry, not at the first selected function.
          (*handoff-delay-us* (when (trace-request-id *trace-log*)
                                (- (monotonic-us) (trace-context-captured-us *trace-context*)))))
     ,@body))

(defun sextant.runtime:trace-callback (function &key boundary)
  "Wrap FUNCTION at submission, preserving its arguments, values and non-local exits."
  (let ((context (sextant.runtime:capture-trace-context :boundary boundary)))
    (lambda (&rest args)
      (sextant.runtime:with-trace-context (context)
        (apply function args)))))

(defun trace-label (value)
  (let ((s (handler-case (value-preview value) (error () "?"))))
    (subseq s 0 (min (length s) 160))))

(defun trace-time-us (log)
  (- (monotonic-us) (trace-log-origin log)))

(defun trace-definition (symbol)
  ;; Resolve once, before encapsulation changes the definition SBCL sees.
  (ignore-errors
    (let ((location (loop for source in (sb-introspect:find-definition-sources-by-name symbol :function)
                          thereis (sbcl-source-location source symbol))))
      (when location
        (destructuring-bind (path line column) location
          (make-json-object "path" path "line" (1+ line) "column" (1+ column)))))))

(defun record-trace (log name source kind values selection start parent handoff &optional call)
  (let* ((*tracing-internal* t)
         (now (if call (trace-time-us log) start))
         (thread (thread-id sb-thread:*current-thread*))
         (indices nil) (labels nil) (witnesses nil))
    (loop for value in values for i from 0 below 12
          when (or (eq selection :all) (member i selection)) do
            (push i indices)
            (push (trace-label value) labels)
            (push (unless (sb-ext:stack-allocated-p value)
                    (sb-ext:make-weak-pointer value)) witnesses))
    (bt:with-lock-held ((trace-log-lock log))
      (unless (eq log *trace-log*) (return-from record-trace nil))
      (let* ((ring (trace-log-events log))
             (i (trace-log-cursor log))
             (id (or call (incf (trace-log-next-call log))))
             (event (make-json-object
                     "seq" (1+ i) "threadId" thread "callId" id "parentId" parent
                     "kind" kind "function" name "timeUs" now
                     "indices" (or (nreverse indices) (json-empty-array))
                     "values" (or (nreverse labels) (json-empty-array)))))
        (when source (push (cons "definition" source) event))
        (when (trace-request-id log)
          (push (cons "requestId" (trace-context-request *trace-context*)) event)
          (when handoff
            (push (cons "handoff" t) event)
            (push (cons "handoffDelayUs" *handoff-delay-us*) event)
            (when (trace-context-boundary *trace-context*)
              (push (cons "boundary" (trace-context-boundary *trace-context*)) event))))
        (when call (push (cons "durationUs" (- now start)) event))
        (setf (aref ring (mod i (length ring)))
              (make-trace-record :event event :witnesses (nreverse witnesses)))
        (incf (trace-log-cursor log))
        id))))

(defun tracing-wrapper (symbol log arguments returns)
  (let ((name (format nil "~A::~A" (package-name (symbol-package symbol)) (symbol-name symbol)))
        (definition (sb-ext:make-weak-pointer (sb-ext:unencapsulated-function symbol)))
        (location (trace-definition symbol)))
    (lambda (original &rest args)
      (if (or *in-debugger* *tracing-internal* (not (eq log *trace-log*))
              (and *worker-client* (not (eq *worker-client* *debug-client*))))
          (apply original args)
          (let* ((start (trace-time-us log))
                 ;; DEFUN updates the wrapped function in place. Never label
                 ;; its new calls with the old definition's coordinates.
                 (source (when (and location (eq (sb-ext:weak-pointer-value definition)
                                                 (sb-ext:unencapsulated-function original)))
                           location))
                 ;; A function can still be running when the trace is replaced.
                 (parent (trace-parent log))
                 (handoff (and (null *parent-call*) *handoff-delay-us*))
                 (id (record-trace log name source "call" args arguments start parent handoff))
                 (*parent-call* (cons log id))
                 (normal nil))
            (unwind-protect
                 (let ((results (multiple-value-list (apply original args))))
                   (setf normal t)
                   (record-trace log name source "return" results returns start parent handoff id)
                   (values-list results))
              (unless normal
                (record-trace log name source "unwind" nil nil start parent handoff id))))))))

(defun stop-tracing ()
  (let ((log (shiftf *trace-log* nil)))
    (when log
      ;; An in-flight call can keep the wrapper alive beyond detach.
      (bt:with-lock-held ((trace-log-lock log))
        (fill (trace-log-events log) nil)
        (setf (trace-log-cursor log) 0))
      (dolist (symbol (trace-log-functions log))
        (ignore-errors (sb-int:unencapsulate symbol 'sextant-trace))))))

(defun capture-positions (capture key)
  (if (not capture) :all
      (let ((positions (json-get capture key)))
        (unless (and (listp positions) (<= (length positions) 12)
                     (every (lambda (n) (typep n '(integer 0 11))) positions))
          (error "~A must contain positions from 0 to 11" key))
        positions)))

(defun set-traced-functions (names &optional capture)
  (let ((arguments (capture-positions capture "arguments"))
        (returns (capture-positions capture "returns"))
        (symbols (remove-duplicates
                  (loop for name in names for symbol = (find-symbol-in-packages name)
                        unless (breakable-p symbol) do (error "Cannot trace ~A" name)
                        collect symbol))))
    (stop-tracing)
    (when symbols
      (let ((log (make-trace-log)))
        (setf *trace-log* log)
        (handler-case
            (dolist (symbol symbols)
              (sb-int:encapsulate symbol 'sextant-trace (tracing-wrapper symbol log arguments returns))
              (push symbol (trace-log-functions log)))
          (error (e) (stop-tracing) (error e)))))
    (make-json-object "functions" (or names (json-empty-array)))))

(defun trace-records (&optional thread request)
  (let ((log *trace-log*))
    (when log
      (bt:with-lock-held ((trace-log-lock log))
        (loop with ring = (trace-log-events log)
              with end = (trace-log-cursor log)
              for i from (max 0 (- end (length ring))) below end
              for entry = (aref ring (mod i (length ring)))
              for event = (trace-record-event entry)
              when (and (or (null thread) (eql (json-get event "threadId") thread))
                        (or (null request) (eql (json-get event "requestId") request)))
                collect entry)))))

(defun stop-trace-records (thread request)
  ;; A physical worker can also run work outside a request. Do not attribute
  ;; its prior requests to an unrelated stop on that worker.
  (if request (trace-records nil request)
      (remove-if (lambda (record) (json-get (trace-record-event record) "requestId"))
                 (trace-records thread))))

(defun correlate-value (observations value entry role location)
  ;; Look up actual values, never the printed preview. Keep one recent witness
  ;; per role, within this request or unscoped thread. Identity is not data flow.
  (let* ((previous (gethash value observations))
         (evidence (if (or (numberp value) (characterp value) (symbolp value))
                       "possible" "sameObject"))
         (matches
           (loop for (kind . target) in previous
                 unless (and (equal role kind)
                             (eql (json-get target "callId") (json-get location "callId"))
                             (eql (json-get target "frameId") (json-get location "frameId")))
                   collect (acons "evidence" evidence target))))
    (setf (gethash value observations)
          (acons role (acons "role" role location)
                 (remove role previous :key #'car :test #'equal)))
    (if matches (acons "matches" matches entry) entry)))

(defun trace-snapshots (record observations role)
  (let* ((event (trace-record-event record))
         (positions (json-get event "indices"))
         (labels (json-get event "values")))
    (or (when (listp positions)
          (loop for index in positions for label in labels
                for pointer in (trace-record-witnesses record)
                for item = (make-json-object "index" index "value" label)
                collect
                (multiple-value-bind (value valid) (when pointer (sb-ext:weak-pointer-value pointer))
                  (if valid
                      (correlate-value observations value item role
                                       (make-json-object "callId" (json-get event "callId")
                                                         "index" index))
                      item))))
        (json-empty-array))))

(defun trace-tree (records &optional (scopes (make-hash-table)))
  "Preorder rows keep deep recursion out of both protocol encoders.
An evicted parent or entry is marked, never reconstructed by guessing."
  (let ((by-id (make-hash-table)) (children (make-hash-table)) roots rows)
    (dolist (record records)
      (let* ((event (trace-record-event record))
             (thread (json-get event "threadId"))
             ;; Thread and request IDs come from the same non-reusing allocator.
             (request (json-get event "requestId"))
             (scope (or request thread))
             (observations (or (gethash scope scopes)
                               (setf (gethash scope scopes) (make-hash-table :test 'eql))))
             (id (json-get event "callId"))
             (parent (json-get event "parentId"))
             (kind (json-get event "kind"))
             (entering (equal kind "call"))
             (row (gethash id by-id)))
        (unless row
          (setf row (make-json-object
                     "callId" id "parentId" parent "threadId" thread
                     "function" (json-get event "function")
                     "startUs" (- (json-get event "timeUs") (or (json-get event "durationUs") 0))
                     "status" "active" "arguments" (json-empty-array) "returns" (json-empty-array)))
          (when (json-get event "definition")
            (push (cons "definition" (json-get event "definition")) row))
          (when request (push (cons "requestId" request) row))
          (dolist (key '("handoff" "handoffDelayUs" "boundary"))
            (let ((field (assoc key event :test #'equal)))
              (when field (push field row))))
          (unless entering (push (cons "entryMissing" t) row))
          (setf (gethash id by-id) row)
          (if parent (push id (gethash parent children)) (push id roots)))
        (if entering
            (setf (cdr (assoc "arguments" row :test #'equal)) (trace-snapshots record observations "argument"))
            (progn
              (setf (cdr (assoc "status" row :test #'equal)) kind
                    (cdr (assoc "returns" row :test #'equal)) (trace-snapshots record observations "return"))
              (push (cons "durationUs" (json-get event "durationUs")) (gethash id by-id))))))
    (maphash (lambda (parent ids)
               (unless (gethash parent by-id)
                 (dolist (id ids)
                   (push (cons "parentMissing" t) (gethash id by-id))
                   (push id roots))))
             children)
    (labels ((visit (id depth)
               (push (acons "depth" depth (gethash id by-id)) rows)
               (dolist (child (sort (gethash id children) #'<)) (visit child (1+ depth)))))
      (dolist (root (sort roots #'<)) (visit root 0)))
    (make-json-object "calls" (or (nreverse rows) (json-empty-array)))))

(defun trace-command (tokens)
  (let (capture functions)
    (dolist (token tokens)
      (cond ((starts-with-subseq "--" token)
             (let* ((equals (position #\= token))
                    (option (subseq token 2 equals)))
               (unless (and equals (member option '("arguments" "returns") :test #'equal))
                 (error "Use --arguments=0,1 or --returns=0; empty selects none"))
               (let ((value (subseq token (1+ equals))))
                 (push (cons option (unless (zerop (length value))
                                      (mapcar #'parse-integer (cl-ppcre:split "," value))))
                       capture))))
            (t (push token functions))))
    (unless functions (error "Select a function to trace"))
    (set-traced-functions (nreverse functions) capture)))

(defun trace-report (&optional thread)
  (with-output-to-string (stream)
    (dolist (record (if thread (stop-trace-records thread (trace-request-id *trace-log*))
                        (trace-records)))
      (let* ((event (trace-record-event record))
             (labels (json-get event "values")))
        (format stream "~D [~D] ~@[request ~D ~]~:[~;handoff ~]~@[~A ~]~@[~D us ~]#~D ~A ~A ~{~A~^, ~}~%"
                (json-get event "seq") (json-get event "threadId")
                (json-get event "requestId") (json-get event "handoff")
                (json-get event "boundary") (json-get event "handoffDelayUs")
                (json-get event "callId") (json-get event "kind")
                (json-get event "function") (when (listp labels) labels))))))
