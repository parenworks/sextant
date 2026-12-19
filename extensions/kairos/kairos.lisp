(defpackage :sextant-kairos
  (:use :cl :sextant.ext :sextant.source))
(in-package :sextant-kairos)

(defclass kairos (indexed-extension) ()
  (:documentation "Open-file defschema and defattribute lookup, query variable navigation, and literal type checks. No database connection."))
(defstruct token word start end)

(defun variable-p (token)
  (and (token-p token) (char= #\? (char (token-word token) 0))))

(defun token-range (text token)
  (make-range text (token-start token) (token-end token)))

(defun query-forms (text)
  "Collect only complete qualified query forms, without interning or reading source."
  (unless (search "kairos:q" text :test #'char-equal)
    (return-from query-forms nil))
  (let ((cursor 0) (after-open nil) (stack nil) (queries nil))
    (loop for (start end) = (multiple-value-list (next-token text cursor))
          while start do
      (let ((word (subseq text start end)))
        (cond
          ((equal word "(") (when stack (push nil stack)))
          ((equal word ")")
           (when stack
             (let ((form (nreverse (pop stack))))
               (if stack (push form (first stack)) (push form queries)))))
          (stack (push (make-token :word word :start start :end end) (first stack)))
          ((and after-open (member word '("kairos:q" "kairos:q-first" "kairos:q-all")
                                   :test #'string-equal))
           (push nil stack)))
        (setf cursor end after-open (equal word "("))))
    (nreverse queries)))

(defun query-variables (form)
  ;; Do not infer bindings for disjunctions, negations, rules, aggregates
  ;; or computed clauses. An unknown query is not an erroneous query.
  (let (selected patterns inputs)
    (loop for (key value) on form by #'cddr do
      (unless (token-p key) (return-from query-variables nil))
      (let ((word (token-word key)))
        (cond ((string-equal word ":select") (setf selected value))
              ((string-equal word ":where") (setf patterns value))
              ((string-equal word ":in") (setf inputs value)))))
    (when (and (consp selected) (every #'variable-p selected)
               (consp patterns)
               (every (lambda (pattern)
                        (and (consp pattern) (= 3 (length pattern))
                             (every #'token-p pattern)
                             (let ((entity (first pattern)))
                               (or (variable-p entity)
                                   (string-equal "nil" (token-word entity))
                                   (every #'digit-char-p (token-word entity))))))
                      patterns)
               (listp inputs))
      (let ((bindings (loop for pattern in patterns append (remove-if-not #'variable-p pattern))))
        (loop while inputs for input = (pop inputs) do
          (cond ((variable-p input) (push input bindings))
                ((and (token-p input) inputs
                      (member (token-word input) '(":as-of" ":at-time" ":since" ":history")
                              :test #'string-equal))
                 (pop inputs))
                (t (return-from query-variables nil))))
        (values selected bindings)))))

(defun binding-for (token bindings)
  (find (token-word token) bindings :key #'token-word :test #'string-equal))

(defun projection-warnings (text)
  (loop for form in (query-forms text) append
    (multiple-value-bind (selected bindings) (query-variables form)
      (loop for token in selected unless (binding-for token bindings)
            collect (make-json-object
                     "source" "Kairos" "code" "unbound-projection" "severity" 2
                     "range" (token-range text token)
                     "message" (format nil "~A is selected but not bound in :where or :in."
                                       (token-word token)))))))

(defun binding-location (uri text line column)
  (let ((offset (line-col-to-offset text line column)))
    (dolist (form (query-forms text))
      (multiple-value-bind (selected bindings) (query-variables form)
        (dolist (token selected)
          (when (<= (token-start token) offset (token-end token))
            (let ((binding (binding-for token bindings)))
              (when binding
                (return-from binding-location
                  (make-json-object "uri" uri "range" (token-range text binding)))))))))))

(defstruct attribute name type cardinality location)

(defun schema-declaration (form)
  (cond ((equal (head form) "kairos:defattribute") (rest (children form)))
        ((equal (head (parent form)) "kairos:defschema") (children form))))

(defmethod index-document ((provider kairos) uri text)
  (loop for form in (nodes text) when (form-p form) append
    (destructuring-bind (&optional name type card &rest rest) (schema-declaration form)
      (declare (ignore rest))
      (when (and (word name) (word type))
        (list (make-attribute :name (word name) :type (word type)
                              :cardinality (or (word card) ":db.card/one")
                              :location (location uri text name)))))))

(defun attribute-position-p (node)
  (let ((form (parent node)))
    (or (and (eq node (argument form 1))
             (inside form "kairos:q" "kairos:q-all" "kairos:q-first")
             (eq (parent form) (option (inside form "kairos:q" "kairos:q-all" "kairos:q-first")
                                       ":where")))
        (and (eq node (argument form 2))
             (member (head form) '("kairos:make-datom" "kairos:tx-assert" "kairos:tx-retract")
                     :test #'equal)))))

(defmethod at-point ((provider kairos) operation uri text line column)
  (let* ((node (node-at text (line-col-to-offset text line column)))
         (entries (workspace-records provider))
         (attr (find (word node) entries :key #'attribute-name :test #'equal)))
    (cond
      ((and node (eq operation :completion) (attribute-position-p node))
       (choices text node (mapcar #'attribute-name entries) "Kairos schema attribute"))
      ((and node (eq operation :completion)
            (eq node (second (schema-declaration (parent node)))))
       (choices text node '(":db.type/integer" ":db.type/instant" ":db.type/ref"
                            ":db.type/string" ":db.type/boolean" ":db.type/uuid"
                            ":db.type/float" ":db.type/bytes") "Kairos value type"))
      ((and attr (or (attribute-position-p node) (schema-declaration (parent node))))
       (case operation
         (:definition (attribute-location attr))
         (:hover (hover "Kairos: `~A` ~A (~A)" (word node) (attribute-type attr)
                        (attribute-cardinality attr)))))
      ((and (eq operation :definition) (word node) (char= #\? (char (word node) 0)))
       (binding-location uri text line column)))))

(defun incompatible-literal-p (node type)
  (let ((value (word node)))
    (and value (closed-p node)
         (cond ((literal node)
                (member type '(":db.type/integer" ":db.type/boolean" ":db.type/ref") :test #'equal))
               ((cl-ppcre:scan "^[+-]?[0-9]+$" value)
                (member type '(":db.type/string" ":db.type/boolean") :test #'equal))
               ((equal value "t") (member type '(":db.type/string" ":db.type/integer") :test #'equal))))))

(defmethod diagnostics ((provider kairos) uri text)
  (let ((entries (workspace-records provider)))
    (append
     (projection-warnings text)
     (loop for node in (nodes text) for name = (word node)
           when (and entries name (char= #\: (char name 0)) (attribute-position-p node))
             append
               (let* ((matches (remove-if-not (lambda (a) (equal name (attribute-name a))) entries))
                      (value (second (member node (children (parent node))))))
                 (cond
                   ((and (null matches) (find #\/ name)
                         (some (lambda (a)
                                 (alexandria:starts-with-subseq (subseq name 0 (1+ (position #\/ name)))
                                                               (attribute-name a))) entries))
                    (list (issue "Kairos" "unknown-attribute" text node
                                 "~A is not declared in the open schemas." name)))
                   ((and value matches
                         (every (lambda (a) (incompatible-literal-p value (attribute-type a))) matches))
                    (list (issue "Kairos" "attribute-type" text value
                                 "~A expects ~A." name (attribute-type (first matches)))))))))))

(register-extension "kairos" 'kairos)
