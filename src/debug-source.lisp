(in-package :sextant)

(defstruct frame-site path text offset form root line column)

(defun runtime-source (stop path)
  (multiple-value-bind (snapshot found) (gethash path (suspension-sources stop))
    (if found snapshot
        (setf (gethash path (suspension-sources stop))
              (when (and (uiop:absolute-pathname-p path) (probe-file path)
                         (member (pathname-type path) '("lisp" "cl" "lsp" "asd") :test #'string-equal))
                (uiop:read-file-string path))))))

(defun frame-form (text offset number)
  ;; Ordinary SBCL subform numbers count nonempty cons forms in preorder.
  ;; Do not guess across reader transformations or execute the Lisp reader.
  (let* ((fragment (subseq text offset (min (length text) (+ offset 65536))))
         (nodes (sextant.source:nodes fragment))
         (root (first nodes)))
    (when (and root (sextant.source:form-p root) (sextant.source:closed-p root))
      (values root
              (loop with cursor = 0
                    for node in nodes
                    for start = (sextant.source:start node)
                    while (< start (sextant.source:end root))
                    when (>= start cursor) do
                      (let ((vectorp (and (sextant.source:form-p node) (plusp start)
                                          (char= #\# (char fragment (1- start))))))
                        ;; SBCL does not descend into literal vectors, even nested lists.
                        (when (find-if (lambda (ch) (find ch "`#,|\\"))
                                       fragment :start cursor :end (if vectorp (1- start) start))
                          (return nil))
                        (setf cursor (if vectorp (sextant.source:end node) start))
                        (cond (vectorp nil)
                              ((sextant.source:children node)
                               (when (zerop number) (return node))
                               (decf number))
                              ((and (sextant.source:word node) (char= #\' (char fragment start)))
                               (decf number)))))))))

(defun resolve-site (stop frame)
  (unless (live-frame-raw frame)
    (return-from resolve-site
      (let ((location (symbol-definition-location (symbol-name (live-frame-name frame)))))
        (when location
          (destructuring-bind (path line col) location
            (make-frame-site :path path :line line :column col))))))
  (let* ((loc (sb-di:frame-code-location (live-frame-raw frame)))
         (source (sb-di:code-location-debug-source loc))
         (name (sb-di:debug-source-namestring source))
         (path (and name (uiop:native-namestring (translate-logical-pathname name))))
         (text (and path (runtime-source stop path)))
         (starts (sb-di:debug-source-start-positions source))
         (top (sb-di:code-location-toplevel-form-offset loc))
         (offset (and starts top (< -1 top (length starts)) (aref starts top))))
    (when (and text offset (< offset (length text))
               (eql (file-write-date path) (sb-di:debug-source-created source)))
      (multiple-value-bind (root form)
          (frame-form text offset (sb-di:code-location-form-number loc))
        (when root
          (let* ((pos (+ offset (sextant.source:start (or form root))))
                 (point (offset-to-line-col text pos)))
            (make-frame-site :path path :text text :offset offset :root root :form form
                             :line (car point) :column (cdr point))))))))

(defun site-for (stop frame)
  (let ((site (or (live-frame-source frame)
                  (setf (live-frame-source frame)
                        (or (ignore-errors (resolve-site stop frame)) :unknown)))))
    (unless (eq site :unknown) site)))

(defun stack-frame-entry (stop frame)
  (let* ((site (site-for stop frame))
         (client (suspension-client stop))
         (item (make-json-object
                "id" (live-frame-id frame) "name" (princ-to-string (live-frame-name frame))
                "line" (if site (+ (debug-client-line-base client) (frame-site-line site)) 0)
                "column" (if site (+ (debug-client-column-base client) (frame-site-column site)) 0)
                "canRestart" (if (ignore-errors
                                    (sb-debug:frame-has-debug-tag-p (live-frame-raw frame))) t :false))))
    (if site
        (push (cons "source" (make-json-object "path" (frame-site-path site)
                                               "name" (file-namestring (frame-site-path site)))) item)
        (when (live-frame-raw frame) (push (cons "presentationHint" "subtle") item)))
    item))

(defun stack-trace (stop args)
  (let* ((frames (suspension-frames stop))
         (total (length frames))
         (first (min total (max 0 (or (json-get args "startFrame") 0))))
         (levels (or (json-get args "levels") 0)))
    (make-json-object "totalFrames" total "stackFrames"
                      (or (loop for frame in (nthcdr first frames)
                                repeat (if (plusp levels) levels total)
                                collect (stack-frame-entry stop frame))
                          (json-empty-array)))))

(in-package :sextant.source)

(defvar *binding-forms* (make-hash-table :test 'equal))

(defun sextant.runtime:register-binding-form (operator index)
  "Identify a trusted macro's lambda list by its zero-based position in the form."
  (check-type index (integer 1 *))
  (setf (gethash (string-downcase operator) *binding-forms*) index))

(defun parameter-bindings (params)
  (loop with mode = nil
        for param in (children params)
        for name = (word param)
        for spec = (if (form-p param) (argument param 0) param)
        if (and name (char= #\& (char name 0))) do (setf mode name)
        else append
          (remove nil
                  (list (if (and (equal mode "&key") spec (form-p spec))
                            (argument spec 1) spec)
                        (when (member mode '("&optional" "&key") :test #'equal)
                          (argument param 2))))))

(defun binding-list (node)
  (let ((op (head node)))
    (cond ((equal op "lambda") (argument node 1))
          ((equal op "defun") (argument node 2))
          ((equal op "defmethod") (find-if #'form-p (cddr (children node))))
          ((gethash op *binding-forms*) (argument node (gethash op *binding-forms*))))))

(defun visible-bindings (form)
  "Nearest first. Only map simple lexical bindings, never arbitrary equal tokens."
  (loop for node = form then (parent node) while node
        for group = (argument node 1)
        append
        (cond
          ((member (head node) '("let" "let*") :test #'equal)
           (when group
             (loop for binding in (children group)
                   until (and (equal (head node) "let*")
                              (contains-offset-p binding (start form)))
                   unless (and (equal (head node) "let") (contains-offset-p group (start form)))
                     collect (if (form-p binding) (argument binding 0) binding))))
          ((equal (head node) "multiple-value-bind")
           (when (and group (argument node 2) (>= (start form) (end (argument node 2))))
             (children group)))
          (t (let ((params (binding-list node)))
               (when (and params (>= (start form) (end params)))
                 (parameter-bindings params)))))))

(in-package :sextant)

(defun inline-range (text start end)
  (flet ((position-at (offset)
           (let* ((point (offset-to-line-col text offset))
                  (extra (count-if (lambda (ch) (> (char-code ch) #xffff)) text
                                   :start (- offset (cdr point)) :end offset)))
             (make-json-object "line" (car point) "character" (+ (cdr point) extra)))))
    (make-json-object "start" (position-at start) "end" (position-at end))))

(defun in-viewport (span viewport)
  (flet ((before-p (a b)
           (let ((line (json-get a "line")) (other (json-get b "line")))
             (or (< line other)
                 (and (= line other) (< (json-get a "character") (json-get b "character")))))))
    (or (not viewport)
        (and (before-p (json-get span "start") (json-get viewport "end"))
             (before-p (json-get viewport "start") (json-get span "end"))))))

(defun binding-range (site bindings locals name)
  (let ((binding (find name bindings :key #'sextant.source:word :test #'string-equal)))
    (when (and binding (= 1 (count name locals :key #'car :test #'equal)))
      (let ((offset (frame-site-offset site)))
        (inline-range (frame-site-text site) (+ offset (sextant.source:start binding))
                      (+ offset (sextant.source:end binding)))))))

(defun matches-datum-p (stop value)
  (let ((condition (suspension-condition stop)))
    (and (typep condition 'type-error) (eql value (type-error-datum condition)))))

(defun inline-values (stop id path text viewport)
  (let* ((frame (get-live-frame stop id)) (site (site-for stop frame)))
    (when (and site (frame-site-form site) text path
               (equal (frame-site-path site) path)
               (string= text (frame-site-text site))
               (string= text (uiop:read-file-string path)))
      (let ((bindings (sextant.source::visible-bindings (frame-site-form site)))
            (locals (frame-bindings frame)))
        (loop for (name . value) in locals
              for range = (binding-range site bindings locals name)
              when (and range (in-viewport range viewport))
                collect (make-json-object
                         "range" range "text"
                         (format nil "~A = ~A~:[~; (matches error datum)~]"
                                 name (value-preview value) (matches-datum-p stop value))))))))

(defun handle-inline-values (params)
  (let* ((uri (json-get (json-get params "textDocument") "uri"))
         (id (json-get (json-get params "context") "frameId"))
         (text (document-text uri)))
    (or (ignore-errors
          (on-owner (stop-owner id)
                    (lambda (stop)
                      (inline-values stop id (uri-to-path uri) text (json-get params "range")))))
        (json-empty-array))))

(defun inspection-expression (site)
  (let* ((form (frame-site-form site))
         (offset (frame-site-offset site))
         (start (+ offset (sextant.source:start form)))
         (end (+ offset (sextant.source:end form))))
    (if (> (- end start) 200)
        (concatenate 'string (subseq (frame-site-text site) start (+ start 197)) "...")
        (subseq (frame-site-text site) start end))))

(defun inspection-frame (stop frame observations)
  (let* ((entry (stack-frame-entry stop frame))
         (site (site-for stop frame))
         (form (and site (frame-site-form site)))
         (bindings (when form (sextant.source::visible-bindings form)))
         (locals (ignore-errors (frame-bindings frame)))
         (variables
           (loop for (name . value) in locals repeat 32
                 for range = (binding-range site bindings locals name)
                 collect (let ((var (variable-entry stop name value)))
                           (when range (push (cons "bindingRange" range) var))
                           (when (matches-datum-p stop value) (push (cons "matchesDatum" t) var))
                           (correlate-value observations value var "binding"
                                            (make-json-object "frameId" (live-frame-id frame)
                                                              "frame" (json-get entry "name")
                                                              "name" name))))))
    (when form (push (cons "expression" (inspection-expression site)) entry))
    (when (nthcdr 32 locals) (push (cons "moreBindings" t) entry))
    (acons "bindings" (or variables (json-empty-array)) entry)))

(defun inspection-trace (stop args)
  "One owner-thread snapshot. Frame and object references remain live until resume."
  (let* ((selected (json-get args "frameId"))
         (thread (suspension-id stop))
         (condition (suspension-condition stop))
         (frames (suspension-frames stop))
         (request (trace-request-id *trace-log*))
         (history (stop-trace-records thread request))
         (observations (make-hash-table :test 'eql))
         (scopes (make-hash-table)))
    (unless (or selected (json-get args "threadId")) (error "Select a frame or thread"))
    (when selected (get-live-frame stop selected))
    (when (and (json-get args "threadId") (not (eql thread (json-get args "threadId"))))
      (error "Frame does not belong to this thread"))
    (setf (gethash (or request thread) scopes) observations)
    (let* ((tree (trace-tree (last history 48) scopes))
           (visible (loop for frame in frames
                          when (or (eq frame (first frames)) (application-frame-p frame)
                                   (eql selected (live-frame-id frame)))
                            collect frame))
           (page (subseq visible 0 (min 12 (length visible)))))
      ;; Keep a deeper frame explicitly selected by the user in the bounded view.
      (when (and selected (not (find selected page :key #'live-frame-id)))
        (setf (first (last page)) (get-live-frame stop selected)))
      (make-json-object
       "threadId" thread
       "requestId" request
       "condition" (when condition (condition-summary condition))
       "conditionReference" (if condition (object-handle stop condition) 0)
       ;; Visit callers first so the innermost frame points back to its callers.
       "frames" (or (reverse (loop for frame in (reverse page)
                                   collect (inspection-frame stop frame observations)))
                    (json-empty-array))
       "hiddenFrames" (- (length frames) (length page))
       "calls" (json-get tree "calls")
       "events" (or (mapcar #'trace-record-event (last history 12)) (json-empty-array))
       "restarts" (or (loop for r in (suspension-restarts stop) for i from 0 repeat 16
                            collect (make-json-object "index" i "name" (string (restart-name r))))
                      (json-empty-array))))))
