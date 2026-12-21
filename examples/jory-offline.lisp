;;;; Synthetic Jory FETCH exercise. No edge, reader, real account or mailbox.
(in-package #:cl-user)

(let* ((root (uiop:pathname-parent-directory-pathname
              (uiop:pathname-directory-pathname *load-truename*)))
       (*standard-output* *error-output*))
  (push root asdf:*central-registry*)
  (dolist (dir (list (or (uiop:getenv "JORY_DIR") (merge-pathnames "../lisp/jory/" root))
                     (or (uiop:getenv "C3PO_IMAP_DIR")
                         (merge-pathnames "../lisp/c3po/modules/imap/" root))))
    (push (truename (uiop:ensure-directory-pathname dir)) asdf:*central-registry*))
  (ql:quickload '(:sextant/runtime :jory) :silent t))

(defpackage #:sextant-jory-demo (:use #:cl))
(in-package #:sextant-jory-demo)

(defun synthetic-message ()
  (apply #'concatenate '(vector (unsigned-byte 8))
         (mapcar #'c3po-imap:crlf
                 '("Subject: Synthetic fixture" "MIME-Version: 1.0"
                   "Content-Type: multipart/mixed; boundary=sample" ""
                   "--sample" "Content-Type: text/plain" "" "first part"
                   "--sample" "Content-Type: text/plain" "" "second part"
                   "--sample--"))))

(defun consume-section (section payload)
  (declare (optimize (debug 3) (speed 0)))
  ;; Deliberate consumer error: IMAP permits NIL when a section is absent.
  (restart-case
      (unless (vectorp payload)
        (error 'type-error :datum payload :expected-type 'vector))
    (accept-absent ()
      :report "Accept the missing section and finish the FETCH response."
      (format t "Accepted absent section ~D~%" section))))

(defun deferred-consumer ()
  ;; Capture while SEND-LITERAL is still on the stack. Only the synthetic
  ;; consumer moves to another worker, never the session or its source.
  (let ((context (sextant.runtime:capture-trace-context)))
    (lambda ()
      (sextant.runtime:with-trace-context (context)
        (sextant.runtime:with-debugging (consume-section 3 nil))))))

(defun exercise (index debug async)
  (let* ((key (format nil "~64,'0D-~64,'0D" 1 2))
         (message (synthetic-message))
         (output (make-string-output-stream))
         (pending nil)
         (source (jory::make-source
                  :principal "fixture" :index index
                  :list-entries (lambda () (list key))
                  :read-entry (lambda (requested)
                                (assert (equal requested key))
                                message)))
         (session (jory:make-jory-session
                   :source source
                   :verify (lambda (name token)
                             (when (and (equal name "fixture") (equal token "synthetic")) name))
                   :send (lambda (bytes)
                           (let ((chunk (sb-ext:octets-to-string bytes :external-format :ascii)))
                             (when (and debug (equal chunk "BODY[3] NIL"))
                               (if async (setf pending (deferred-consumer))
                                   (consume-section 3 nil)))
                             (write-string chunk output))))))
    (unwind-protect
         (progn
           (jory:session-opened session)
           (jory:session-received session (c3po-imap:crlf "a LOGIN fixture synthetic"))
           (jory:session-received session (c3po-imap:crlf "b EXAMINE INBOX"))
           (assert (eq :selected (jory:session-state session)))
           ;; Trace only the FETCH, after setup and before closing the session.
           (when debug
             (format t "Socket: ~A~%Attach, enable tracing, then press Return.~%" (sextant.runtime:start))
             (finish-output)
             (read-line)
             (assert (sextant.runtime:attached-p)))
           (let ((command (c3po-imap:crlf
                           "c UID FETCH 1 (ENVELOPE BODYSTRUCTURE BODY.PEEK[2] BODY.PEEK[3])")))
             (flet ((receive-command ()
                      (sextant.runtime:with-debugging
                        (jory:session-received session (subseq command 0 13))
                        (jory:session-received session (subseq command 13)))))
               (if async (sextant.runtime:with-trace-request () (receive-command))
                   (receive-command))))
           (when pending
             (sb-thread:join-thread (sb-thread:make-thread pending :name "Synthetic section consumer")))
           (let ((wire (get-output-stream-string output)))
             (dolist (expected '("UID 1" "ENVELOPE" "Synthetic fixture" "BODYSTRUCTURE"
                                 "\"MIXED\"" "BODY[2] {11}" "second part" "BODY[3] NIL"
                                 "c OK FETCH completed"))
               (assert (search expected wire)))
             (format t "PASS synthetic FETCH: multipart, section 2, absent section 3~%")))
      (jory:session-closed session)
      (when debug (sextant.runtime:stop)))))

(uiop:with-temporary-file (:stream stream :pathname index :prefix "sextant-jory-" :type "idx")
  (write-line "1" stream)
  :close-stream
  (let ((args (uiop:command-line-arguments)))
    (exercise index (member "--debug" args :test #'equal) (member "--async" args :test #'equal))))
