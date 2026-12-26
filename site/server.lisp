;;;; Public walkthrough, separate from Sextant's editor and debugger processes.
(require :asdf)
(let ((root (truename (or (uiop:getenv "FLUXION_ROOT") "../../Fluxion/"))))
  (push root asdf:*central-registry*)
  (assert (equal root (truename (asdf:system-source-directory "fluxion")))))
(dolist (system '("fluxion/hunchentoot" "fluxion/client"))
  (if (find-package :quicklisp)
      (uiop:symbol-call :quicklisp :quickload system :silent t)
      (asdf:load-system system)))

(defpackage #:sextant.site
  (:use #:cl)
  (:local-nicknames (#:fx #:fluxion)))
(in-package #:sextant.site)

;; Close list items explicitly: indentation before the next tag is visible
;; in the preformatted source pane and must not become an extra code line.
(setf spinneret:*html-style* :tree)

;; A small, synchronous version of tests/debug-fixture.lisp. A restart has
;; dynamic extent: do not hold a thread or a suspended frame between clicks.
(defun score (issues weight)
  (restart-case
      (progn
        (unless (numberp weight)
          (error 'type-error :datum weight :expected-type 'number))
        (* issues weight))
    (use-weight (value) (* issues value))))

(defun recover-score (replacement)
  (handler-bind ((type-error
                   (lambda (condition)
                     (when (and (null (type-error-datum condition))
                                (find-restart 'use-weight condition))
                       (invoke-restart 'use-weight replacement)))))
    (score 12 nil)))

(defun control (label op &optional secondary)
  (spinneret:with-html-string
    (:button :type "button" :class (if secondary "secondary" "primary")
      :data-disable-during-request t :data-on-click (format nil "/action/lesson/step?op=~A" op)
      label)))

(defun source-view (state &aux (*print-pretty* nil))
  (spinneret:with-html-string
    (:div :class "source"
      (:div :class "tab" "debug-fixture.lisp" (:span "adapted"))
      (:ol :start "9"
        (:li "  (" (:b "let") " ((issues " (:i "12") "))")
        (:li "    (" (:b "restart-case"))
        (:li "        (" (:b "progn"))
        (:li "          (" (:b "unless") " (numberp weight)")
        (:li :class (unless (integerp state) "stop") "            (" (:b "error") " 'type-error :datum weight")
        (:li "                   :expected-type 'number))")
        (:li "          (list (* issues weight) project))")
        (:li :class (when (integerp state) "resumed") "      (" (:i "use-weight") " (value)")
        (:li "        (format t " (:em "\"Recovered: ~D~%\""))
        (:li "                (* issues value))))")))))

(defun inspector (state)
  (spinneret:with-html-string
    (:div :class "inspector"
      (:p :class "tab" (if (integerp state) "Output" "Stack frame") (:span "FIXTURE-FAILURE"))
      (:div :class "inspection"
        (case state
          (:stopped
           (:h3 "TYPE-ERROR")
           (:p "NIL is not of type NUMBER. The calculation stopped before it could multiply two values.")
           (:raw (control "Inspect frame" "inspect")))
          (:inspect
           (:h3 "Local variables")
           (:dl (:dt "ISSUES") (:dd "12") (:dt "WEIGHT") (:dd :class "fault" "NIL"))
           (:p "The issue count is valid. The caller passed NIL instead of a numeric weight.")
           (:raw (control "Show restarts" "restarts")))
          (:choose
           (:h3 "USE-WEIGHT")
           (:p "The program offers a way to continue. Choose a replacement weight for the 12 issues.")
           (:div :class "options"
             (:raw (control "Use 2" "two" t))
             (:raw (control "Use 3" "three"))
             (:raw (control "Use 5" "five" t))))
          (otherwise
           (:h3 :class "success" (:output (format nil "Recovered: ~D" (recover-score state))))
           (:p (format nil "12 issues at weight ~D. The restart returned a score without changing the source." state))
           (:raw (control "Try another weight" "again"))))))))

(fx:defcomponent lesson
  :id "lesson"
  :slots ((stage :accessor stage :cell t :initform :stopped))
  :render
  (let ((state (stage self)))
    (spinneret:with-html-string
      (:div :id "lesson"
        (:div :class "toolbar"
          (:span :class (if (integerp state) "done" "paused")
            (if (integerp state) "Resumed" "Paused at line 13"))
          (:raw (control "Reset" "reset" t)))
        (:div :class "workspace"
          (:raw (source-view state))
          (:div :aria-live "polite" :aria-atomic "true" (:raw (inspector state))))))))

(fx:defaction lesson :step (self params)
  (let ((op (fx:action-field params "op")))
    (fx:with-transaction
      (let ((state (stage self)))
        (cond
          ((equal op "reset") (setf (stage self) :stopped))
          ((and (eq state :stopped) (equal op "inspect")) (setf (stage self) :inspect))
          ((and (eq state :inspect) (equal op "restarts")) (setf (stage self) :choose))
          ((and (integerp state) (equal op "again")) (setf (stage self) :choose))
          ((eq state :choose)
           (let ((weight (cdr (assoc op '(("two" . 2) ("three" . 3) ("five" . 5)) :test #'equal))))
             (when weight (setf (stage self) weight))))))))
  nil)

(defparameter *template* (uiop:read-file-string "index.html"))
(defparameter *marker* "<!-- lesson -->")
(defparameter *split* (or (search *marker* *template*) (error "Missing lesson marker")))
(defparameter *runtime* (fluxion.client:client-js-string))

(defun home (app session env)
  (declare (ignore app env))
  (let ((body (concatenate 'string (subseq *template* 0 *split*)
                           (fx:render (fx:session-component session "lesson"))
                           (subseq *template* (+ *split* (length *marker*))))))
    (list 200 '(:content-type "text/html; charset=utf-8" :cache-control "no-store"
                :x-frame-options "DENY" :referrer-policy "no-referrer"
                :content-security-policy "default-src 'self'; object-src 'none'; frame-ancestors 'none'; base-uri 'none'")
          (list (fx:render-page
                 :title "Sextant | Language tools and debugging for Common Lisp"
                 :head-html "<link rel='icon' href='/mark.svg'><link rel='stylesheet' href='/site.css'>
<meta name='description' content='Navigate Common Lisp source, inspect a live stack frame and recover with a restart. Try the guided example in Sextant for Emacs, Neovim, Vim and VS Code.'>"
                 :csrf-token (fx:session-csrf-token session)
                 :script-path "/fluxion.js?views=1" :body-html body)))))

(defparameter *assets*
  '(("/site.css" "text/css" "site.css")
    ("/mark.svg" "image/svg+xml" "mark.svg")
    ("/instrument.svg" "image/svg+xml" "instrument.svg")
    ("/debug.png" "image/png" "../docs/screenshots/emacs-debug.png")
    ("/manrope.woff2" "font/woff2" "fonts/manrope.woff2")
    ("/mono.woff2" "font/woff2" "fonts/ibm-plex-mono.woff2")
    ("/newsreader.woff2" "font/woff2" "fonts/newsreader-italic.woff2")))

(defun routes (handler)
  (lambda (env)
    (let* ((path (getf env :path-info))
           (method (getf env :request-method))
           (asset (assoc path *assets* :test #'equal)))
      (cond
        ((and (member method '(:get :head)) asset)
         (list 200 (list :content-type (second asset)) (truename (third asset))))
        ((and (member method '(:get :head)) (equal path "/fluxion.js"))
         (list 200 '(:content-type "application/javascript") (list *runtime*)))
        ((and (eq method :head) (equal path "/"))
         '(200 (:content-type "text/html; charset=utf-8") nil))
        ((or (and (eq method :get) (member path '("/" "/sse") :test #'equal))
             (and (eq method :post) (equal path "/action/lesson/step")))
         (funcall handler env))
        (t '(404 (:content-type "text/plain") ("Not found")))))))

(defvar *stopping* nil)
(defun main ()
  (let* ((*default-pathname-defaults* (uiop:getcwd))
         (app (fx:make-fluxion-app :server :hunchentoot
                                  :port (parse-integer (or (uiop:getenv "PORT") "5314"))
                                  :session-cookie-name "sextant-site" :session-ttl 1200
                                  :parameter-keys :string :max-streams 64 :max-thread-count 128
                                  :max-accept-count 160 :listen-backlog 128
                                  :request-log nil :reactive-scope :session)))
    (fx:add-middleware app #'routes)
    (fx:register-component-factory app "lesson" (lambda () (make-instance 'lesson)) :recover t)
    (dolist (signal (list sb-unix:sigint sb-unix:sigterm))
      (sb-sys:enable-interrupt signal (lambda (&rest args) (declare (ignore args)) (setf *stopping* t))))
    (unwind-protect
         (progn (fx:start app #'home :address "127.0.0.1" :debug nil)
                (loop until *stopping* do (sleep .25)))
      (fx:stop app))))

(let ((output (uiop:getenv "SEXTANT_SITE_BUILD")))
  (if output
      (sb-ext:save-lisp-and-die output :executable t :save-runtime-options t
                                :toplevel (lambda () (sb-ext:disable-debugger) (main) (sb-ext:exit)))
      (main)))
