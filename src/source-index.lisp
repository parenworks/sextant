(in-package :sextant)

;;; ============================================================
;;; Source File Indexer
;;; Provides ANSI-portable definitions and references by reading
;;; source files with CL:READ, no sb-introspect needed.
;;; ============================================================

;;; --- Index data structures ---

(defstruct index-entry
  "A definition found by the source indexer."
  (name     "" :type string)    ; Uppercased symbol name
  (package  "" :type string)    ; Package name, or "" if unknown
  (kind     :function)          ; :function :macro :generic :method :variable
                                ; :parameter :constant :class :struct :condition
  (file     "" :type string)    ; Absolute filesystem path
  (line     0  :type fixnum)    ; 0-based line
  (col      0  :type fixnum)    ; 0-based column
  (arglist  nil)                ; Lambda list (for functions/macros), or NIL
  (doc      nil)
  (exports  nil)                ; Literal DEFPACKAGE exports for unloaded packages
  (uri      nil))               ; file:// URI (cached)

(defstruct ref-entry
  "A symbol reference found by the source indexer."
  (name "" :type string)
  (file "" :type string)
  (line 0  :type fixnum)
  (col  0  :type fixnum)
  (uri  nil))

;;; --- Global index tables ---

(defvar *definition-index* (make-hash-table :test 'equal)
  "Map from uppercased symbol name to list of index-entry structs.")

(defvar *reference-index* (make-hash-table :test 'equal)
  "Map from uppercased symbol name to list of ref-entry structs.")

(defvar *indexed-files* (make-hash-table :test 'equal)
  "Set of files that have been indexed (path -> timestamp).")

(defvar *index-lock* (bt:make-lock "source-index-lock")
  "Lock protecting all index tables.")

(defvar *source-package* nil)

(defun symbol-parts (text)
  "Return the uppercase bare name, canonical qualifier and double-colon flag."
  (let ((colon (position #\: text)))
    (if (null colon)
        (values (string-upcase text) nil nil)
        (let* ((internal (and (< (1+ colon) (length text)) (char= #\: (char text (1+ colon)))))
               (qualifier (if (zerop colon) "KEYWORD" (string-upcase (subseq text 0 colon))))
               (*package* (or (and *source-package* (find-package *source-package*)) *package*))
               (pkg (find-package qualifier)))
          (values (string-upcase (subseq text (+ colon (if internal 2 1))))
                  (if pkg (package-name pkg) qualifier) internal)))))

(defun declaration-position (text pos)
  ;; CL:READ starts before whitespace and comments, not at the definition.
  (let* ((open (sextant.ext:next-token text pos))
         (end (and open (nth-value 1 (sextant.ext:next-token text (1+ open)))))
         (name (and end (sextant.ext:next-token text end))))
    (or name open pos)))

;;; --- Definition form recognition ---

(defparameter *definition-operators*
  '(("DEFUN"             . :function)
    ("DEFMACRO"          . :macro)
    ("DEFGENERIC"        . :generic)
    ("DEFMETHOD"         . :method)
    ("DEFVAR"            . :variable)
    ("DEFPARAMETER"      . :parameter)
    ("DEFCONSTANT"       . :constant)
    ("DEFCLASS"          . :class)
    ("DEFSTRUCT"         . :struct)
    ("DEFINE-CONDITION"  . :condition)
    ("DEFTYPE"           . :type)
    ("DEFPACKAGE"        . :package))
  "Alist of (operator-name . kind) for recognized definition forms.")

(defun definition-form-p (form)
  "If FORM is a definition form, return (kind name arglist) or NIL.
NAME is returned as an uppercase string."
  (when (and (consp form) (symbolp (car form)))
    (let* ((op-name (symbol-name (car form)))
           (entry (assoc op-name *definition-operators* :test #'string-equal)))
      (when (and entry (cdr form))
        (let ((kind (cdr entry))
              (name-form (second form)))
          ;; Extract the symbol name
          (let ((name (cond
                        ;; (defmethod foo :around ((x bar) y) ...)
                        ;; or (defmethod foo ((x bar) y) ...)
                        ((and (eq kind :method)
                              (symbolp name-form))
                         (symbol-name name-form))
                        ;; (defstruct (foo (:constructor ...)) slot ...)
                        ;; or (defstruct foo slot ...)
                        ((and (eq kind :struct)
                              (consp name-form))
                         (let ((sname (car name-form)))
                           (when (symbolp sname)
                             (symbol-name sname))))
                        ((and (eq kind :package) (stringp name-form)) name-form)
                        ((symbolp name-form)
                         (symbol-name name-form))
                        ;; (defun (setf foo) ...)
                        ((and (consp name-form)
                              (eq (car name-form) 'setf)
                              (symbolp (second name-form)))
                         (format nil "(SETF ~a)" (symbol-name (second name-form))))
                        (t nil))))
            (when name
              (let ((arglist (extract-arglist kind form)))
                (list kind (string-upcase name) arglist)))))))))

(defun extract-arglist (kind form)
  "Extract the lambda list from a definition FORM, if applicable."
  (case kind
    ((:function :macro :generic)
     (when (>= (length form) 3)
       (third form)))
    (:method
     ;; Skip qualifiers to find the lambda list
     (let ((rest (cddr form)))
       (loop for item in rest
             when (listp item) return item)))
    (t nil)))

(defun definition-docstring (kind form)
  (case kind
    ((:function :macro :type)
     ;; A string as the only body form is a return value, not documentation.
     (when (and (cddddr form) (stringp (fourth form))) (fourth form)))
    ((:variable :constant :parameter)
     (when (stringp (fourth form)) (fourth form)))
    ((:generic :class :condition :package)
     (loop for option in (cddr form)
           when (and (consp option) (eq (first option) :documentation)
                     (stringp (second option))) return (second option)))))

;;; --- Read-based file indexing ---

(defun index-file (path)
  "Use the same character positions and package context before and after save."
  (handler-case
      (let* ((file (truename path))
             (name (uiop:native-namestring file))
             (text (uiop:read-file-string file))
             (count (index-buffer (path-to-uri name) text)))
        (index-references-in-text text name)
        (bt:with-lock-held (*index-lock*)
          (setf (gethash name *indexed-files*) (get-universal-time)))
        count)
    (error (e) (lsp-log "Index error for ~a: ~a" path e) 0)))

(defun index-references-in-text (text file-path)
  "Scan TEXT for symbol references and add them to *reference-index*.
Finds occurrences of known definition names in non-comment, non-string positions."
  (let ((refs nil))
    ;; Collect all defined names we know about
    (let ((known-names nil))
      (bt:with-lock-held (*index-lock*)
        (maphash (lambda (name entries)
                   (declare (ignore entries))
                   (push name known-names))
                 *definition-index*))
      ;; For each known name, find occurrences in this file
      (dolist (name known-names)
        (let ((positions (find-symbol-positions-in-code text name)))
          (dolist (pos positions)
            (push (make-ref-entry
                   :name name
                   :file file-path
                   :line (car pos)
                   :col (cdr pos)
                   :uri (path-to-uri file-path))
                  refs)))))
    ;; Store references
    (bt:with-lock-held (*index-lock*)
      ;; Remove old refs for this file
      (maphash (lambda (name entries)
                 (setf (gethash name *reference-index*)
                       (remove file-path entries
                               :key #'ref-entry-file :test #'string=)))
               *reference-index*)
      ;; Add new
      (dolist (ref refs)
        (push ref (gethash (ref-entry-name ref) *reference-index*))))))

(defun find-symbol-positions-in-code (text name)
  "Find all positions of symbol NAME in TEXT, excluding comments and strings.
Returns list of (line . col) pairs."
  (let ((results nil)
        (target (string-downcase name))
        (downcased (string-downcase text))
        (len (length text))
        (tlen (length name)))
    (let ((pos 0))
      (loop
        (let ((found (search target downcased :start2 pos)))
          (unless found (return))
          ;; Check word boundaries
          (when (and (or (zerop found)
                        (not (symbol-char-p (char text (1- found)))))
                    (or (= (+ found tlen) len)
                        (not (symbol-char-p (char text (+ found tlen))))))
            ;; Check not in comment or string
            (unless (in-comment-or-string-p text found)
              (push (offset-to-line-col text found) results)))
          (setf pos (1+ found)))))
    (nreverse results)))

(defun in-comment-or-string-p (text offset)
  "Return T if OFFSET in TEXT is inside a comment or string literal."
  (let ((in-string nil)
        (escape nil))
    (loop for i from 0 below offset
          for c = (char text i)
          do (cond
               (escape (setf escape nil))
               ((char= c #\\) (setf escape t))
               ((char= c #\")
                (setf in-string (not in-string)))
               ((and (not in-string) (char= c #\;))
                ;; Rest of line is comment
                (let ((eol (position #\Newline text :start i)))
                  (if (or (null eol) (>= offset eol))
                      ;; offset is in or past this comment line
                      (if (null eol)
                          (return t)   ; in comment to end of file
                          (if (< offset eol)
                              (return t)
                              (setf i eol)))
                      ;; offset is before end of line, skip to eol
                      (setf i eol))))))
    in-string))

;;; --- Buffer indexing (for unsaved content) ---

(defun read-index-form (stream text pos eof)
  (handler-case (read stream nil eof)
    (package-error (condition)
      ;; An unloaded dependency in a body must not hide that declaration
      ;; or the rest of the file. Only resume at a known top-level boundary.
      (let* ((open (sextant.ext:next-token text pos))
             (node (find open (sextant.source:nodes text) :key #'sextant.source:start)))
        (unless (and node (not (sextant.source:parent node)) (sextant.source:form-p node)
                     (sextant.source:closed-p node) (>= (sextant.source:end node) (file-position stream)))
          (error condition))
        (file-position stream (sextant.source:end node))
        (when (member (sextant.source:head node) '("defun" "defmacro" "deftype") :test #'equal)
          (let* ((args (sextant.source:argument node 2))
                 (body (sextant.source:argument node 3))
                 (doc (and body (sextant.source:literal body) (sextant.source:argument node 4))))
            (when (and args (sextant.source:form-p args))
              ;; Read the header only, with *READ-EVAL* disabled by INDEX-BUFFER.
              (ignore-errors
                (read-from-string
                 (concatenate 'string (subseq text open (sextant.source:end (if doc body args)))
                              " nil)"))))))))))

(defun index-buffer (uri text)
  "Index the in-memory buffer TEXT for document URI.
Used for didOpen/didChange to keep the index current before saving."
  (let ((file-path (uri-to-path uri))
        (definitions nil))
    (handler-case
        (with-input-from-string (stream text)
          (let ((*package* (or (find-package "COMMON-LISP-USER")
                               *package*))
                (*read-eval* nil)
                (eof (gensym)))
            ;; Read forms and track positions
            (loop
              (let ((pos (file-position stream)))
                (handler-case
                    (let ((form (read-index-form stream text pos eof)))
                      (when (eq form eof) (return))
                      (let ((def-info (definition-form-p form)))
                        (when def-info
                          (destructuring-bind (kind name arglist) def-info
                            (let ((line-col (offset-to-line-col text (declaration-position text pos))))
                              (push (make-index-entry
                                     :name name
                                     :package (sextant.source:package-at text pos)
                                     :kind kind
                                     :file file-path
                                     :line (car line-col)
                                     :col (cdr line-col)
                                     :arglist arglist
                                     :doc (definition-docstring kind form)
                                     :exports (when (eq kind :package)
                                                (loop for (key . names) in (cddr form)
                                                      when (eq key :export)
                                                        append (mapcar #'string names)))
                                     :uri uri)
                                    definitions))))))
                  (error () (return)))))))
      (error (e)
        (lsp-log "Buffer index error for ~a: ~a" uri e)))
    ;; Update global index
    (bt:with-lock-held (*index-lock*)
      (remove-file-from-index file-path)
      (dolist (def definitions)
        (push def (gethash (index-entry-name def) *definition-index*))))
    (length definitions)))

;;; --- ASDF system indexing ---

(defun system-source-files (system-name)
  "Get all source file paths for an ASDF system.
Returns a list of pathname strings."
  (handler-case
      (let ((system (asdf:find-system system-name nil)))
        (when system
          (let ((files nil))
            (labels ((collect-components (component)
                       (typecase component
                         (asdf:cl-source-file
                          (let ((path (asdf:component-pathname component)))
                            (when (and path (probe-file path))
                              (push (namestring (truename path)) files))))
                         (asdf:module
                          (dolist (child (asdf:component-children component))
                            (collect-components child))))))
              (collect-components system))
            (nreverse files))))
    (error (e)
      (lsp-log "Error finding system files for ~a: ~a" system-name e)
      nil)))

(defun index-system (system-name)
  "Index all source files of an ASDF system.
Returns the total number of definitions found."
  (let ((files (system-source-files system-name))
        (total 0))
    (lsp-log "Indexing system ~a (~d files)" system-name (length files))
    (dolist (file files)
      (let ((count (index-file file)))
        (incf total count)
        (lsp-log "  ~a: ~d definitions" (file-namestring file) count)))
    (lsp-log "Index complete: ~d definitions across ~d files" total (length files))
    total))

(defun index-directory (dir &optional (extension "lisp"))
  "Index all .lisp files under directory DIR recursively."
  (let ((total 0)
        (pattern (make-pathname :directory (append (pathname-directory dir)
                                                   '(:wild-inferiors))
                                :name :wild
                                :type extension)))
    (dolist (file (directory pattern))
      (incf total (index-file file)))
    total))

;;; --- Index queries ---

(defun indexed-public-p (package name)
  ;; Caller holds the index lock. Without a loaded package or declaration
  ;; we cannot establish visibility, so keep source navigation available.
  (let ((pkg (find-package package)))
    (if pkg
        (eq :external (nth-value 1 (find-symbol name pkg)))
        (let ((declaration (find :package (gethash package *definition-index*) :key #'index-entry-kind)))
          (or (not declaration) (member name (index-entry-exports declaration) :test #'equal))))))

(defun index-lookup-definitions (name)
  "Look up all definitions of NAME in the index.
Returns a list of index-entry structs."
  (multiple-value-bind (bare qualifier internal) (symbol-parts name)
    (bt:with-lock-held (*index-lock*)
      (when (or (not qualifier) internal (indexed-public-p qualifier bare))
        (let* ((entries (gethash bare *definition-index*))
               (package (or qualifier *source-package*))
               (local (when package
                        (remove-if-not (lambda (e) (equal package (index-entry-package e))) entries))))
          (or local (unless qualifier entries)))))))

(defun index-lookup-references (name)
  "Look up all references to NAME in the index.
Returns a list of ref-entry structs."
  (bt:with-lock-held (*index-lock*)
    (gethash (string-upcase name) *reference-index*)))

(defun index-definitions-in-file (file-path)
  "Return all definition entries whose file matches FILE-PATH.
Entries are returned sorted by line number ascending."
  (let ((results nil))
    (bt:with-lock-held (*index-lock*)
      (maphash (lambda (name entries)
                 (declare (ignore name))
                 (dolist (entry entries)
                   (when (string= (index-entry-file entry) file-path)
                     (push entry results))))
               *definition-index*))
    (sort results #'< :key #'index-entry-line)))

(defun index-find-enclosing-definition (file-path line)
  "Find the definition entry in FILE-PATH that encloses LINE (0-based).
Returns the index-entry whose start line is the largest value <= LINE,
or NIL if no definition encloses the line."
  (let ((entries (index-definitions-in-file file-path))
        (best nil))
    (dolist (entry entries)
      (when (and (<= (index-entry-line entry) line)
                 (member (index-entry-kind entry)
                         '(:function :macro :generic :method)))
        ;; Pick the latest-starting definition that encloses the line
        (when (or (null best)
                  (> (index-entry-line entry) (index-entry-line best)))
          (setf best entry))))
    best))

(defun index-search-symbols (query &optional (limit 100))
  "Search the index for symbols matching QUERY (substring match).
Returns a list of index-entry structs."
  (let ((uquery (string-upcase query))
        (results nil)
        (count 0))
    (bt:with-lock-held (*index-lock*)
      (maphash (lambda (name entries)
                 (when (and (< count limit)
                            (search uquery name))
                   (dolist (entry entries)
                     (when (< count limit)
                       (push entry results)
                       (incf count)))))
               *definition-index*))
    (nreverse results)))

(defun index-completions (prefix qualifier internal)
  "Prefer declarations in the editing package over same-named siblings."
  (bt:with-lock-held (*index-lock*)
    (loop for name being the hash-keys of *definition-index* using (hash-value entries)
          when (starts-with-subseq prefix name)
            append (let ((entry (or (find (or qualifier *source-package*) entries
                                          :key #'index-entry-package :test #'equal)
                                    (unless qualifier (first entries)))))
                     (when (and entry (or (not qualifier) internal (indexed-public-p qualifier name)))
                       (list (list (string-downcase name)
                                   (index-kind-to-lsp-completion-kind (index-entry-kind entry))
                                   (index-entry-package entry))))))))

;;; --- Kind conversion ---

(defun index-kind-to-lsp-completion-kind (kind)
  "Convert an index-entry kind to LSP CompletionItemKind number."
  (case kind
    (:function   3)   ; Function
    (:macro      14)  ; Keyword (macro)
    (:generic    3)   ; Function
    (:method     3)   ; Function
    (:variable   6)   ; Variable
    (:parameter  6)   ; Variable
    (:constant   21)  ; Constant
    (:class      7)   ; Class
    (:struct     22)  ; Struct
    (:condition  7)   ; Class
    (:type       25)  ; TypeParameter
    (:package    9)   ; Module
    (t           6))) ; Variable

(defun index-kind-to-lsp-symbol-kind (kind)
  "Convert an index-entry kind to LSP SymbolKind number."
  (case kind
    (:function   12)  ; Function
    (:macro      14)  ; Constant (macro)
    (:generic    6)   ; Method
    (:method     6)   ; Method
    (:variable   13)  ; Variable
    (:parameter  13)  ; Variable
    (:constant   14)  ; Constant
    (:class      5)   ; Class
    (:struct     23)  ; Struct
    (:condition  5)   ; Class
    (:type       26)  ; TypeParameter
    (:package    4)   ; Package
    (t           13)))

;;; --- Index maintenance ---

(defun remove-file-from-index (file-path)
  "Remove all index entries for FILE-PATH. Caller must hold *index-lock*."
  (maphash (lambda (name entries)
             (let ((remaining (remove file-path entries
                                      :key #'index-entry-file :test #'string=)))
               (if remaining
                   (setf (gethash name *definition-index*) remaining)
                   (remhash name *definition-index*))))
           *definition-index*)
  ;; Also remove references
  (maphash (lambda (name entries)
             (let ((remaining (remove file-path entries
                                      :key #'ref-entry-file :test #'string=)))
               (if remaining
                   (setf (gethash name *reference-index*) remaining)
                   (remhash name *reference-index*))))
           *reference-index*))

(defun clear-index ()
  "Clear all index data."
  (bt:with-lock-held (*index-lock*)
    (clrhash *definition-index*)
    (clrhash *reference-index*)
    (clrhash *indexed-files*)))

(defun index-stats ()
  "Return a summary of the current index state as a string."
  (bt:with-lock-held (*index-lock*)
    (let ((def-count 0)
          (ref-count 0)
          (file-count (hash-table-count *indexed-files*)))
      (maphash (lambda (k v) (declare (ignore k)) (incf def-count (length v)))
               *definition-index*)
      (maphash (lambda (k v) (declare (ignore k)) (incf ref-count (length v)))
               *reference-index*)
      (format nil "~d definitions, ~d references across ~d files"
              def-count ref-count file-count))))
