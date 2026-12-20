(in-package :sextant.source)

;; No READ, package lookup or macroexpansion. Open lists extend to EOF so
;; completion still works while the user is typing. Nodes are read-only.
(defstruct (node (:conc-name nil) (:print-object print-node))
  start end parent children spelling literal form-p closed-p)

(defun word (node)
  (and node (spelling node)))

(defun print-node (node stream)
  (print-unreadable-object (node stream :type t)
    (format stream "~A ~D:~D" (or (word node) "list") (start node) (end node))))

(defun parse-source (text)
  (let ((cursor 0) (current nil) (result nil))
    (loop for (a b) = (multiple-value-list (next-token text cursor))
          while a do
      (setf cursor b)
      (if (char= #\) (char text a))
          (when current
            (setf (end current) b (closed-p current) t
                  (children current) (nreverse (children current))
                  current (parent current)))
          (let* ((listp (char= #\( (char text a)))
                 (quoted (char= #\" (char text a)))
                 (closed (and (not listp)
                              (or (not quoted) (and (> (- b a) 1) (char= #\" (char text (1- b)))))))
                 (node (make-node :start a :end (if listp (length text) b)
                                  :form-p listp :closed-p closed :parent current
                                  :spelling (unless listp (string-downcase (subseq text a b)))
                                  :literal (when quoted (subseq text (1+ a) (if closed (1- b) b))))))
            (push node result)
            (when current (push node (children current)))
            (when listp (setf current node)))))
    (loop while current do
      (setf (children current) (nreverse (children current)) current (parent current)))
    (nreverse result)))

(defvar *snapshots* (make-hash-table :test 'eq :weakness :key :synchronized t))

(defun nodes (text)
  "Share the immutable parse for the lifetime of this document revision."
  (or (gethash text *snapshots*)
      (setf (gethash text *snapshots*) (parse-source text))))

(defun contains-offset-p (node offset)
  (and node (<= (start node) offset (end node))))

(defun node-at (text offset)
  (find-if (lambda (n) (and (not (form-p n)) (contains-offset-p n offset))) (nodes text)))

(defun argument (node index)
  (and node (nth index (children node))))

(defun head (node)
  (let ((first (argument node 0)))
    (when first (word first))))

(defun package-at (text offset)
  "Resolve ordinary IN-PACKAGE forms without loading or interning source."
  (loop with name = "COMMON-LISP-USER"
        for node in (nodes text) while (<= (end node) offset)
        when (and (null (parent node)) (closed-p node)
                  (member (head node) '("in-package" "cl:in-package" "common-lisp:in-package")
                          :test #'equal))
          do (let* ((arg (argument node 1))
                    (word (word arg)))
               (when word
                 (setf name (or (literal arg) (string-upcase (string-left-trim ":'" word))))))
        finally (return (let ((package (find-package name)))
                          (if package (package-name package) name)))))

(defun enclosing-form (text offset &optional top)
  (let ((node (find-if (lambda (item)
                         (and (form-p item) (closed-p item)
                              (or (not top) (null (parent item)))
                              (contains-offset-p item offset)))
                       (nodes text) :from-end t)))
    (when node (cons (start node) (end node)))))

(defun option (node key)
  (second (member key (children node) :key #'word :test #'equal)))

(defun inside (node &rest heads)
  "Nearest enclosing list headed by one of HEADS, including NODE itself."
  (loop for n = node then (parent n) while n
        when (member (head n) heads :test #'equal) return n))

(defun span (text node)
  (make-range text (start node) (end node)))

(defun location (uri text node)
  (make-json-object "uri" uri "range" (span text node)))

(defun hover (control &rest args)
  (make-json-object "contents" (apply #'format nil control args)))

(defun choices (text node labels detail &key (kind 10))
  "Complete a symbol or the contents of a literal, retaining its delimiters."
  (when (and node labels)
    (let* ((prefix (or (literal node) (word node)))
           (range (if (literal node)
                      (make-range text (1+ (start node)) (- (end node) (if (closed-p node) 1 0)))
                      (span text node)))
           (items (loop for label in (remove-duplicates labels :test #'equal)
                        when (and prefix (alexandria:starts-with-subseq prefix label
                                                                       :test #'char-equal))
                          collect (make-json-object
                                   "label" label "kind" kind "detail" detail
                                   "textEdit" (make-json-object "range" range "newText" label)))))
      (when items (make-json-object "isIncomplete" :false "items" items)))))

(defun issue (source code text node control &rest args)
  (make-json-object "source" source "code" code "severity" 2 "range" (span text node)
                    "message" (apply #'format nil control args)))

(defclass indexed-extension (extension)
  ((files :initform (make-hash-table :test 'equal) :reader files)
   (lock :initform (bt:make-lock "provider-index") :reader index-lock)))

(defgeneric index-document (provider uri text)
  (:documentation "Return a list of immutable records for this source snapshot."))

(defmethod update-document ((provider indexed-extension) uri text)
  (let ((records (when text (index-document provider uri text))))
    (bt:with-lock-held ((index-lock provider))
      (if records (setf (gethash uri (files provider)) records)
          (remhash uri (files provider))))))

(defun workspace-records (provider)
  (bt:with-lock-held ((index-lock provider))
    (loop for records being the hash-values of (files provider) append records)))
