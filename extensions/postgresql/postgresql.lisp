(defpackage :sextant-postgresql
  (:use :cl :sextant.ext :sextant.source))
(in-package :sextant-postgresql)

(defclass postgresql (indexed-extension) ()
  (:documentation "Offline SQL completion, table and column definitions from literal CREATE TABLE statements. No database connection or query execution."))

(defstruct relation name columns)
(defstruct field name type location)
(defparameter *keywords* '("SELECT" "FROM" "JOIN" "ON" "WHERE" "GROUP BY" "ORDER BY"
                           "LIMIT" "OFFSET" "RETURNING" "UPDATE" "INSERT INTO" "DELETE"
                           "VALUES" "DISTINCT" "HAVING" "WITH" "LEFT JOIN" "AS" "AND" "OR"))

(defun sql-string (node)
  (and node (literal node) (parent node)
       (member (head (parent node))
               '("postmodern:query" "postmodern:execute" "pomo:query" "pomo:execute"
                 "query" "execute" "defparameter" "defvar" "defconstant")
               :test #'equal)
       (not (find #\\ (literal node))) (literal node)))

(defun sql-location (uri text node start end)
  (let ((base (1+ (start node))))
    (make-json-object "uri" uri "range" (make-range text (+ base start) (+ base end)))))

(defmethod index-document ((provider postgresql) uri text)
  (loop for node in (nodes text) for sql = (sql-string node)
        when (and sql (closed-p node)) append
          (multiple-value-bind (a b starts ends)
              (cl-ppcre:scan "(?is)^\\s*create\\s+table\\s+(?:if\\s+not\\s+exists\\s+)?([\\w.]+)\\s*\\((.*)\\)\\s*;?\\s*$" sql)
            (declare (ignore b))
            (when a
              (let* ((s (aref starts 0)) (e (aref ends 0))
                     (table (make-field :name (string-downcase (subseq sql s e))
                                        :type "table" :location (sql-location uri text node s e)))
                     (columns nil))
                (cl-ppcre:do-scans (begin finish lo hi
                                     "(?i)(?:\\(|,)\\s*([a-z_][\\w]*)\\s+([a-z_][\\w]*)" sql)
                  (let ((name (string-downcase (subseq sql (aref lo 0) (aref hi 0)))))
                    (unless (member name '("primary" "foreign" "unique" "constraint" "check")
                                    :test #'equal)
                      (push (make-field :name name :type (subseq sql (aref lo 1) (aref hi 1))
                                        :location (sql-location uri text node (aref lo 0) (aref hi 0)))
                            columns))))
                (list (make-relation :name table :columns (nreverse columns))))))))

(defun query-table (sql)
  (cl-ppcre:register-groups-bind (name)
      ("(?i)\\b(?:from|into|update)\\s+([\\w.]+)" sql)
    (string-downcase name)))

(defun sql-char-p (char)
  (or (alphanumericp char) (find char "_.")))

(defmethod at-point ((provider postgresql) operation uri text line column)
  (let* ((offset (line-col-to-offset text line column)) (node (node-at text offset))
         (sql (sql-string node)))
    (when (and sql (cl-ppcre:scan "(?i)^\\s*(select|update|insert|delete|with)\\b" sql)
               (< (start node) offset) (<= offset (+ 1 (start node) (length sql))))
      (let* ((records (workspace-records provider))
             (tables (mapcar #'relation-name records))
             (relation (find (query-table sql) records :key (lambda (r) (field-name (relation-name r)))
                             :test #'equal))
             (fields (append tables (when relation (relation-columns relation))))
             (a (1+ (or (position-if-not #'sql-char-p text :end offset :from-end t) -1)))
             (b (or (position-if-not #'sql-char-p text :start offset) (length text)))
             (name (subseq text a b))
             (field (find name fields :key #'field-name :test #'string-equal)))
        (case operation
          (:hover (when field (hover "PostgreSQL: `~A` ~A" name (field-type field))))
          (:definition (when field (field-location field)))
          (:completion
           (let* ((prefix (subseq text a offset))
                  (labels (append (mapcar #'field-name fields) *keywords*))
                  (items (loop for label in (remove-duplicates labels :test #'equal)
                               when (alexandria:starts-with-subseq prefix label :test #'char-equal)
                                 collect (make-json-object
                                          "label" label "detail" "PostgreSQL"
                                          "textEdit" (make-json-object "range" (make-range text a b)
                                                                       "newText" label)))))
             (when items (make-json-object "isIncomplete" :false "items" items)))))))))

(defmethod diagnostics ((provider postgresql) uri text)
  (let ((tables (mapcar #'relation-name (workspace-records provider))))
    (when tables
      (loop for node in (nodes text) for sql = (sql-string node)
            for table = (and sql (closed-p node)
                             (cl-ppcre:scan "(?i)^\\s*(select|update|insert|delete)\\b" sql)
                             (query-table sql))
            when (and table (not (find table tables :key #'field-name :test #'equal)))
              collect (issue "PostgreSQL" "unknown-table" text node
                             "Table ~A is absent from open CREATE TABLE statements." table)))))

(register-extension "postgresql" 'postgresql)
