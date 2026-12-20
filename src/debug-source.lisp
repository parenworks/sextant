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
      (let ((form (loop for node in nodes
                        for start = (sextant.source:start node)
                        while (< start (sextant.source:end root))
                        do (cond
                             ((sextant.source:children node)
                              (when (zerop number)
                                (unless (find-if (lambda (ch) (find ch "`#,|\\"))
                                                 fragment :end start)
                                  (return node)))
                              (decf number))
                             ((and (sextant.source:word node) (not (sextant.source:literal node)))
                              ;; A quoted symbol adds an implicit (QUOTE ...) form.
                              (when (char= #\' (char (sextant.source:word node) 0))
                                (decf number)))))))
        (values root form)))))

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
          ((member (head node) '("defun" "lambda") :test #'equal)
           (let ((params (argument node (if (equal (head node) "lambda") 1 2))))
             (when params
               (loop for param in (children params)
                     until (or (form-p param) (char= #\& (char (word param) 0)))
                     collect param)))))))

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

(defun inline-values (stop id path text viewport)
  (let* ((frame (get-live-frame stop id)) (site (site-for stop frame))
         (condition (suspension-condition stop)))
    (when (and site (frame-site-form site) text path
               (equal (frame-site-path site) path)
               (string= text (frame-site-text site))
               (string= text (uiop:read-file-string path)))
      (let ((bindings (sextant.source::visible-bindings (frame-site-form site)))
            (locals (frame-bindings frame))
            (offset (frame-site-offset site)))
        (loop for (name . value) in locals
              for binding = (find name bindings :key #'sextant.source:word :test #'string-equal)
              when (and binding (= 1 (count name locals :key #'car :test #'equal)))
                append
                  (let* ((range (inline-range text (+ offset (sextant.source:start binding))
                                              (+ offset (sextant.source:end binding))))
                         (match (and (typep condition 'type-error)
                                     (eql value (type-error-datum condition)))))
                    (when (in-viewport range viewport)
                      (list (make-json-object
                             "range" range "text"
                             (format nil "~A = ~A~:[~; (matches error datum)~]"
                                     name (value-preview value) match))))))))))

(defun handle-inline-values (params)
  (let* ((uri (json-get (json-get params "textDocument") "uri"))
         (id (json-get (json-get params "context") "frameId"))
         (text (document-text uri)))
    (or (ignore-errors
          (on-owner (stop-owner id)
                    (lambda (stop)
                      (inline-values stop id (uri-to-path uri) text (json-get params "range")))))
        (json-empty-array))))
