(in-package :sextant)

;;; ============================================================
;;; Lisp Introspection
;;; Queries the source index first, then the running image.
;;; sb-introspect calls are behind #+sbcl for portability.
;;; ============================================================

(defun find-symbol-in-packages (name)
  "Find a symbol by NAME string, searching common packages.
Returns (values symbol package) or NIL."
  (multiple-value-bind (uname qualifier internal) (symbol-parts name)
    (when qualifier
      (let ((pkg (find-package qualifier)))
        (return-from find-symbol-in-packages
          (when pkg
            (multiple-value-bind (sym status) (find-symbol uname pkg)
              (when (and status (or internal (eq status :external)))
                (values sym pkg)))))))
    ;; Search standard packages
    (dolist (pkg-name (if *source-package*
                          (list *source-package* "COMMON-LISP" "COMMON-LISP-USER" "KEYWORD")
                          '("COMMON-LISP" "COMMON-LISP-USER" "KEYWORD")))
      (let ((pkg (find-package pkg-name)))
        (when pkg
          (multiple-value-bind (sym status) (find-symbol uname pkg)
            (when status
              (return-from find-symbol-in-packages (values sym pkg)))))))
    ;; Search all packages
    (dolist (pkg (list-all-packages))
      (multiple-value-bind (sym status) (find-symbol uname pkg)
        (when (eq status :external)
          (return-from find-symbol-in-packages (values sym pkg)))))))

(defvar *hover-max-width* 72
  "Soft maximum line width for hover documentation output.")

(defun format-arglist (sym-name arglist &optional (max-width *hover-max-width*))
  "Format SYM-NAME and ARGLIST as a lambda-list string, wrapping long lines.
Each argument goes on its own line when the single-line form exceeds MAX-WIDTH."
  (let* ((name-str (string-downcase sym-name))
         (arg-strs (mapcar (lambda (a) (string-downcase (format nil "~s" a))) arglist))
         (single-line (format nil "(~a~{~^ ~a~})" name-str arg-strs))
         (indent (make-string (+ 2 (length name-str)) :initial-element #\Space)))
    (if (<= (length single-line) max-width)
        single-line
        (with-output-to-string (s)
          (write-char #\( s)
          (write-string name-str s)
          (loop for arg in arg-strs
                do (write-char #\Newline s)
                   (write-string indent s)
                   (write-string arg s))
          (write-char #\) s)))))

(defun clean-docstring (doc)
  "Trim trailing whitespace from each line, collapse multiple blank lines,
and strip leading/trailing blank lines from the result."
  (let ((lines (let (acc)
                 (with-input-from-string (in doc)
                   (loop for line = (read-line in nil nil)
                         while line
                         do (push (string-right-trim '(#\Space #\Tab) line) acc)))
                 (nreverse acc)))
        (out nil)
        (blank-run 0))
    (dolist (line lines)
      (if (string= line "")
          (incf blank-run)
          (progn
            (when (and out (> blank-run 0))
              (push "" out))
            (setf blank-run 0)
            (push line out))))
    (let ((result (nreverse out)))
      (with-output-to-string (s)
        (loop for (line . rest) on result
              do (write-string line s)
              when rest do (write-char #\Newline s))))))

(defun symbol-docstring (symbol entry)
  (or (and entry (index-entry-doc entry))
      (and symbol (or (documentation symbol 'function)
                      (documentation symbol 'variable)
                      (documentation symbol 'type)
                      (documentation symbol 'structure)
                      (documentation symbol 'setf)))))

(defun completion-preview (name)
  "A short signature and summary, without truncating a Markdown code block."
  (let ((entry (first (index-lookup-definitions name))))
    (multiple-value-bind (symbol package) (find-symbol-in-packages name)
      (when (or symbol entry)
        (let* ((*package* (if entry (find-package :cl-user) package))
               (*print-pretty* nil) (*print-length* 12) (*print-level* 4)
               (args (or (and entry (index-entry-arglist entry))
                         (when (and symbol (fboundp symbol))
                           (ignore-errors (sb-introspect:function-lambda-list symbol)))))
               (bare (if entry (index-entry-name entry) (symbol-name symbol)))
               (doc (symbol-docstring symbol entry)))
          (flet ((compact (text limit)
                   (let ((short (string-trim " " (cl-ppcre:regex-replace-all "\\s+" text " "))))
                     (if (> (length short) limit)
                         (concatenate 'string (subseq short 0 (- limit 3)) "...")
                         short))))
            (format nil "~A~@[~%~A~]"
                    (compact (if (or args (and symbol (fboundp symbol))
                                     (and entry (member (index-entry-kind entry) '(:function :macro))))
                                 (format-arglist bare args most-positive-fixnum)
                                 (string-downcase bare)) 104)
                    (when doc (compact doc 220)))))))))

(defun symbol-hover-info (name)
  "Get hover documentation for symbol NAME. Returns a markdown string or NIL."
  ;; Try index first for arglist info
  (let ((index-entries (index-lookup-definitions name)))
    (multiple-value-bind (sym pkg) (find-symbol-in-packages name)
      (when (or sym index-entries)
        (with-output-to-string (s)
          (let* ((entry (first index-entries))
                 (pkg-name (if entry (index-entry-package entry) (package-name pkg)))
                 (bare (if entry (index-entry-name entry) (symbol-name sym))))
            ;; Header + type on one line
            (format s "**~a~a**"
                    (if pkg-name (format nil "~(~a~):" pkg-name) "")
                    (string-downcase bare))
            (cond
              ((and sym (fboundp sym))
               (let ((fn (symbol-function sym)))
                 (cond
                   ((macro-function sym)
                    (format s " - *Macro*~%"))
                   ((typep fn 'generic-function)
                    (format s " - *Generic Function*~%"))
                   ((special-operator-p sym)
                    (format s " - *Special Operator*~%"))
                   (t
                    (format s " - *Function*~%")))
                 ;; Arglist: prefer index, fall back to sb-introspect
                 (let ((arglist (or (and index-entries
                                        (index-entry-arglist (first index-entries)))
                                    #+sbcl
                                    (handler-case
                                        (sb-introspect:function-lambda-list sym)
                                      (error () nil)))))
                   (when arglist
                     (format s "```lisp~%~a~%```~%"
                             (format-arglist
                              (if sym (symbol-name sym) name)
                              arglist))))))
              ;; Index-only definition (not in running image)
              (index-entries
               (let* ((entry (first index-entries))
                      (kind (index-entry-kind entry)))
                 (format s " - *~a* (from source)~%"
                         (string-capitalize (symbol-name kind)))
                 (when (index-entry-arglist entry)
                   (format s "```lisp~%~a~%```~%"
                           (format-arglist bare (index-entry-arglist entry))))))
              ((and sym (boundp sym))
               (format s " - *Variable*~%")
               (format s "`~s`~%" (symbol-value sym)))
              ((and sym (find-class sym nil))
               (format s " - *Class*~%"))
              (t
               (format s " - *Symbol*~%")))
            (when-let ((doc (symbol-docstring sym entry)))
              (format s "---~%~a" (clean-docstring doc)))))))))

(defun symbol-completions (prefix &optional (limit 50))
  "Return a list of completion candidates matching PREFIX.
Each entry is (name kind detail).
Merges results from the source index and the running image."
  (multiple-value-bind (bare qualifier internal) (symbol-parts prefix)
    (let ((results nil) (seen (make-hash-table :test 'equal))
          (target (and qualifier (find-package qualifier))))
      (labels ((add (candidate)
                 (unless (gethash (first candidate) seen)
                   (setf (gethash (first candidate) seen) t)
                   (push candidate results)))
               (collect-symbol (sym package)
                 (when (starts-with-subseq bare (symbol-name sym))
                   (add (list (string-downcase (symbol-name sym))
                              (symbol-completion-kind sym) (package-name package))))))
        (mapc #'add (index-completions bare qualifier internal))
        (cond (qualifier
               (when target
                 (if internal
                     (do-symbols (sym target) (collect-symbol sym target))
                     (do-external-symbols (sym target) (collect-symbol sym target)))))
              (t
               (when-let ((local (and *source-package* (find-package *source-package*))))
                 (do-symbols (sym local)
                   (when (or (fboundp sym) (boundp sym) (find-class sym nil))
                     (collect-symbol sym (or (symbol-package sym) local)))))
               (dolist (pkg (cons (find-package :cl) (list-all-packages)))
                 (when (> (hash-table-count seen) limit) (return))
                 (do-external-symbols (sym pkg) (collect-symbol sym pkg)))))
        (let* ((sorted (stable-sort (nreverse results) #'string< :key #'first))
               (local-first (stable-sort sorted #'< :key
                                         (lambda (item)
                                           (cond ((string-equal bare (first item)) 0)
                                                 ((equal *source-package* (third item)) 1)
                                                 ((equal "COMMON-LISP" (third item)) 2)
                                                 (t 3))))))
          (values (subseq local-first 0 (min limit (length local-first)))
                  (> (length local-first) limit)))))))

(defun symbol-completion-kind (sym)
  "Return LSP CompletionItemKind number for SYM."
  (cond
    ((and (fboundp sym) (macro-function sym)) 14)      ; Keyword (macro)
    ((and (fboundp sym) (special-operator-p sym)) 14)  ; Keyword
    ((and (fboundp sym)
          (typep (symbol-function sym) 'generic-function)) 3) ; Function
    ((fboundp sym) 3)                                   ; Function
    ((find-class sym nil) 7)                            ; Class
    ((boundp sym) 6)                                    ; Variable
    (t 6)))                                             ; Variable

(defvar *source-text-cache* nil
  "Per-request snapshots; several xrefs often refer to the same source file.")

(defun definition-token-offset (text offset name)
  ;; SBCL's character offset precedes the enclosing top-level form. A single
  ;; MACROLET can define many functions, e.g. MAPCAR, MAPLIST and MAPCAN.
  (let ((depth 0) (cursor offset) (first nil) (argument nil))
    (loop
      (multiple-value-bind (start end) (sextant.ext:next-token text cursor)
        (unless start (return first))
        (setf cursor end)
        (case (char text start)
          (#\( (unless first (setf first start))
               (incf depth)
               (setf argument 0))
          (#\) (when (<= (decf depth) 0) (return first))
               (setf argument nil))
          (otherwise
           (when (and name (eql argument 1)
                      (string-equal name text :start2 (1+ (or (position #\: text :start start
                                                                         :end end :from-end t)
                                                            (1- start)))
                                              :end2 end))
             (return start))
           (when argument (incf argument))))))))

#+sbcl
(defun sbcl-source-location (source &optional symbol)
  "Return an editor location or NIL when the compiler's sources aren't installed."
  (let* ((pathname (sb-introspect:definition-source-pathname source))
         (file (and pathname (ignore-errors (probe-file (translate-logical-pathname pathname))))))
    (when file
      (handler-case
          (let* ((path (uiop:native-namestring file))
                 (text (or (and *source-text-cache* (gethash path *source-text-cache*))
                           (let ((contents (uiop:read-file-string file)))
                             (when *source-text-cache*
                               (setf (gethash path *source-text-cache*) contents))
                             contents)))
                 (offset (sb-introspect:definition-source-character-offset source))
                 (pos (when (and offset (< offset (length text)))
                        (definition-token-offset text offset (and symbol (symbol-name symbol)))))
                 (point (offset-to-line-col text (or pos 0))))
            (list path (car point) (cdr point)))
        (file-error () nil)
        (stream-error () nil)))))

(defun symbol-definition-location (name)
  "Find the source location of symbol NAME.
Returns (path line col) or NIL."
  ;; 1. Check source index first
  (let ((entries (index-lookup-definitions name)))
    (when entries
      (let ((entry (first entries)))
        (return-from symbol-definition-location
          (list (index-entry-file entry)
                (index-entry-line entry)
                (index-entry-col entry))))))
  ;; 2. Fall back to sb-introspect on SBCL
  #+sbcl
  (multiple-value-bind (sym) (find-symbol-in-packages name)
    (when (and sym (fboundp sym))
      (let ((source (handler-case
                        (sb-introspect:find-definition-sources-by-name
                         sym :function)
                      (error () nil))))
        (loop for src in source thereis (sbcl-source-location src sym))))))

;;; --- Diagnostics ---

(defun compile-and-collect-diagnostics (text)
  "Compile TEXT in a sandbox and return a list of diagnostics.
Each diagnostic is (line character message severity)
where severity: 1=error, 2=warning, 3=info, 4=hint."
  (let ((diagnostics nil)
        (pkg (find-package "COMMON-LISP-USER")))
    (handler-case
        (with-input-from-string (stream text)
          (let ((*package* pkg)
                (*read-eval* nil))
            (loop for form = (handler-case (read stream nil :eof)
                               (end-of-file () :eof)
                               (reader-error (e)
                                 (push (list 0 0
                                             (format nil "Read error: ~a" e)
                                             1)
                                       diagnostics)
                                 :eof)
                               (error (e)
                                 (push (list 0 0
                                             (format nil "Read error: ~a" e)
                                             1)
                                       diagnostics)
                                 :eof))
                  until (eq form :eof)
                  do (handler-case
                         (let ((warnings nil))
                           (handler-bind
                               ((warning (lambda (w)
                                           (push (format nil "~a" w) warnings)
                                           (muffle-warning w))))
                             (compile nil `(lambda () ,form)))
                           (dolist (w (nreverse warnings))
                             (let ((loc (find-form-line text form)))
                               (push (list (car loc) (cdr loc) w 2)
                                     diagnostics))))
                       (error (e)
                         (let ((loc (find-form-line text form)))
                           (push (list (car loc) (cdr loc)
                                       (format nil "~a" e)
                                       1)
                                 diagnostics)))))))
      (error (e)
        (push (list 0 0 (format nil "~a" e) 1) diagnostics)))
    (nreverse diagnostics)))

(defun find-form-line (text form)
  "Try to find the line number of FORM in TEXT. Returns (line . col).
Falls back to (0 . 0) if not found."
  (declare (ignore form text))
  ;; Without source tracking in READ, best we can do is (0 . 0)
  ;; A more sophisticated approach would use source-tracking read
  (cons 0 0))

;;; --- References ---

(defun find-symbol-references (name)
  "Find all references to symbol NAME.
Uses source index first, falls back to sb-introspect on SBCL.
Returns a list of (path line col) entries."
  (let ((results nil))
    ;; 1. Source index references
    (let ((refs (index-lookup-references name)))
      (dolist (ref refs)
        (push (list (ref-entry-file ref)
                    (ref-entry-line ref)
                    (ref-entry-col ref))
              results)))
    ;; 2. Fall back to / augment with sb-introspect on SBCL
    #+sbcl
    (multiple-value-bind (sym) (find-symbol-in-packages name)
      (when sym
        (flet ((collect-locations (lookup)
                 (dolist (source (ignore-errors (funcall lookup sym)))
                   (when-let ((location (sbcl-source-location source)))
                     (push location results)))))
          (when (fboundp sym) (collect-locations #'sb-introspect:who-calls))
          (when (boundp sym) (collect-locations #'sb-introspect:who-binds))
          (collect-locations #'sb-introspect:who-references)
          (when (macro-function sym) (collect-locations #'sb-introspect:who-macroexpands)))))
    ;; Deduplicate
    (remove-duplicates results :test #'equal)))

;;; --- Workspace Symbols ---

(defun search-workspace-symbols (query &optional (limit 100))
  "Search all known symbols matching QUERY string.
Returns list of (name kind container-name path line col)."
  (let ((results nil)
        (seen (make-hash-table :test 'equal))
        (count 0))
    ;; 1. Source index results (project symbols with accurate locations)
    (let ((index-results (index-search-symbols query limit)))
      (dolist (entry index-results)
        (when (< count limit)
          (let ((name (index-entry-name entry)))
            (unless (gethash name seen)
              (setf (gethash name seen) t)
              (push (list (string-downcase name)
                          (index-kind-to-lsp-symbol-kind (index-entry-kind entry))
                          (string-downcase (index-entry-package entry))
                          (index-entry-file entry)
                          (index-entry-line entry)
                          (index-entry-col entry))
                    results)
              (incf count))))))
    ;; 2. Runtime image symbols (standard CL + loaded libraries)
    (let ((uquery (string-upcase query)))
      (dolist (pkg (list-all-packages))
        (when (>= count limit) (return))
        (do-symbols (sym pkg)
          (when (>= count limit) (return))
          (let ((name (symbol-name sym)))
            (when (and (search uquery name)
                       (not (gethash name seen)))
              (setf (gethash name seen) t)
              (let ((kind (symbol-lsp-kind sym))
                    (pkg-name (package-name pkg))
                    (loc #+sbcl
                         (handler-case
                             (when (fboundp sym)
                               (let ((sources (sb-introspect:find-definition-sources-by-name
                                               sym :function)))
                                 (loop for source in sources
                                       thereis (sbcl-source-location source sym))))
                           (error () nil))
                         #-sbcl nil))
                (push (list (string-downcase name)
                            kind
                            (string-downcase pkg-name)
                            (if loc (first loc) nil)
                            (if loc (second loc) 0)
                            (if loc (third loc) 0))
                      results)
                (incf count)))))))
    (nreverse results)))

(defun symbol-lsp-kind (sym)
  "Return LSP SymbolKind number for SYM."
  (cond
    ((and (fboundp sym) (macro-function sym)) 14)         ; Constant (macro)
    ((and (fboundp sym) (special-operator-p sym)) 14)     ; Constant
    ((and (fboundp sym)
          (typep (symbol-function sym) 'generic-function)) 6) ; Method
    ((fboundp sym) 12)                                     ; Function
    ((find-class sym nil) 5)                               ; Class
    ((boundp sym) 13)                                      ; Variable
    (t 13)))                                               ; Variable

;;; --- Call Hierarchy ---

(defun symbol-incoming-calls (name)
  "Find functions that call the symbol NAME.
Returns list of (caller-name path line col)."
  (let ((results nil))
    ;; Source index references can serve as incoming call approximation
    (let ((refs (index-lookup-references name)))
      (dolist (ref refs)
        (push (list (format nil "ref@~a:~d" (file-namestring (ref-entry-file ref))
                            (ref-entry-line ref))
                    (ref-entry-file ref)
                    (ref-entry-line ref)
                    (ref-entry-col ref))
              results)))
    ;; sb-introspect gives semantic caller info on SBCL
    #+sbcl
    (multiple-value-bind (sym) (find-symbol-in-packages name)
      (when (and sym (fboundp sym))
        (handler-case
            (let ((callers (sb-introspect:who-calls sym)))
              (dolist (caller callers)
                (when-let ((location (sbcl-source-location caller)))
                  (let* ((plist (sb-introspect:definition-source-plist caller))
                         (caller-name (or (getf plist :name)
                                          (format nil "form-~d" (second location)))))
                    (push (cons (format nil "~(~a~)" caller-name) location) results)))))
          (error () nil))))
    (remove-duplicates results :test #'equal)))

(defun symbol-outgoing-calls (name)
  "Find functions that the symbol NAME calls.
This is harder - we compile and inspect the function's references.
Returns list of (callee-name path line col)."
  (multiple-value-bind (sym) (find-symbol-in-packages name)
    (when (and sym (fboundp sym))
      (let ((results nil))
        ;; Use who-calls in reverse - look at the function's constants
        ;; This is an approximation
        (handler-case
            (let ((callees (sb-introspect:who-calls sym)))
              (declare (ignore callees))
              ;; For outgoing, we'd need to analyze the function body
              ;; SBCL doesn't directly support this, so return empty for now
              nil)
          (error () nil))
        results))))

;;; --- Semantic Token Classification ---

(defun classify-symbol (name)
  "Classify a symbol NAME for semantic tokens.
Returns one of: function, macro, special-form, variable, parameter,
class, keyword, comment, or nil."
  (multiple-value-bind (sym pkg) (find-symbol-in-packages name)
    (cond
      ((null sym) nil)
      ((and pkg (string= (package-name pkg) "KEYWORD")) :keyword)
      ((and (fboundp sym) (macro-function sym)) :macro)
      ((and (fboundp sym) (special-operator-p sym)) :special-form)
      ((and (fboundp sym)
            (typep (symbol-function sym) 'generic-function)) :method)
      ((fboundp sym) :function)
      ((find-class sym nil) :class)
      ((and (boundp sym)
            (constantp sym)) :constant)
      ((boundp sym)
       (if (eql (char (symbol-name sym) 0) #\*)
           :special-variable
           :variable))
      (t :variable))))

;;; --- Inlay Hint Helpers ---

(defun function-keyword-params (name)
  "Get keyword parameters for function NAME.
Returns list of keyword parameter names, or NIL."
  (let ((arglist (get-function-arglist name)))
    (when arglist
      (let ((collecting nil)
            (keywords nil))
        (dolist (arg arglist)
          (cond
            ((eq arg '&key) (setf collecting t))
            ((member arg '(&rest &optional &allow-other-keys &aux &body &whole &environment))
             (setf collecting nil))
            (collecting
             (push (cond
                     ((symbolp arg) arg)
                     ((consp arg) (if (consp (car arg))
                                      (caar arg)
                                      (car arg)))
                     (t arg))
                   keywords))))
        (nreverse keywords)))))

(defun get-function-arglist (name)
  "Get the arglist for function NAME from index or runtime.
Returns the lambda list or NIL."
  ;; 1. Source index
  (let ((entries (index-lookup-definitions name)))
    (when entries
      (let ((arglist (index-entry-arglist (first entries))))
        (when arglist (return-from get-function-arglist arglist)))))
  ;; 2. sb-introspect fallback
  #+sbcl
  (multiple-value-bind (sym) (find-symbol-in-packages name)
    (when (and sym (fboundp sym))
      (handler-case
          (sb-introspect:function-lambda-list sym)
        (error () nil)))))

(defun function-reference-count (name)
  "Count how many places reference symbol NAME."
  (let ((count 0))
    ;; Source index references
    (let ((refs (index-lookup-references name)))
      (incf count (length refs)))
    ;; sb-introspect augmentation on SBCL
    #+sbcl
    (multiple-value-bind (sym) (find-symbol-in-packages name)
      (when sym
        (when (fboundp sym)
          (handler-case
              (incf count (length (sb-introspect:who-calls sym)))
            (error () nil)))
        (handler-case
            (incf count (length (sb-introspect:who-references sym)))
          (error () nil))
        (when (boundp sym)
          (handler-case
              (incf count (length (sb-introspect:who-binds sym)))
            (error () nil)))
        (when (macro-function sym)
          (handler-case
              (incf count (length (sb-introspect:who-macroexpands sym)))
            (error () nil)))))
    count))

(defun symbol-signature (name)
  "Get function signature for NAME. Returns (name arglist doc) or NIL."
  (let ((arglist (get-function-arglist name))
        (doc nil))
    ;; Try to get documentation from runtime
    (multiple-value-bind (sym) (find-symbol-in-packages name)
      (when sym
        (setf doc (documentation sym 'function))))
    (when arglist
      (list (string-downcase name)
            arglist
            doc))))
