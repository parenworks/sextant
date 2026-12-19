(defpackage :sextant-spinneret
  (:use :cl :sextant.ext :sextant.source))
(in-package :sextant-spinneret)

(defclass spinneret (extension) ()
  (:documentation "HTML element and attribute completion, invalid nesting and missing image alternative text in Spinneret forms."))

(defparameter *elements*
  '(":html" ":head" ":title" ":meta" ":link" ":style" ":script" ":body" ":main"
    ":section" ":article" ":header" ":footer" ":nav" ":aside" ":dialog" ":div"
    ":p" ":span" ":a" ":img" ":picture" ":source" ":video" ":audio" ":canvas"
    ":br" ":hr" ":strong" ":em" ":code" ":pre" ":h1" ":h2" ":h3" ":h4" ":h5" ":h6"
    ":button" ":form" ":input" ":label" ":select" ":option" ":textarea" ":output"
    ":fieldset" ":legend" ":details" ":summary" ":ul" ":ol" ":li" ":table"
    ":thead" ":tbody" ":tr" ":td" ":th" ":caption" ":time" ":figure" ":figcaption"))

(defun html-p (node)
  (inside node "spinneret:with-html" "spinneret:with-html-string" "with-html" "with-html-string"))

(defun attributes (tag)
  (append '(":id" ":class" ":title" ":style" ":lang" ":role" ":hidden" ":tabindex"
            ":aria-label" ":aria-labelledby" ":aria-hidden" ":data-on-click")
          (cdr (assoc tag '((":img" ":src" ":alt" ":loading" ":height" ":width")
                            (":a" ":href" ":target" ":rel" ":download")
                            (":input" ":name" ":value" ":type" ":required" ":placeholder" ":checked")
                            (":button" ":name" ":type" ":disabled" ":value")
                            (":form" ":action" ":method" ":data-on-submit")
                            (":label" ":for")) :test #'equal))))

(defmethod at-point ((provider spinneret) operation uri text line column)
  (let* ((node (node-at text (line-col-to-offset text line column)))
         (form (and node (parent node))))
    (when (and form (html-p form) (word node) (char= #\: (char (word node) 0)))
      (cond
        ((eq node (argument form 0))
         (case operation
           (:completion (choices text node *elements* "Spinneret element" :kind 14))
           (:hover (when (member (word node) *elements* :test #'equal)
                     (hover "HTML `<~A>`: ~{~A~^, ~}" (subseq (word node) 1)
                            (attributes (word node)))))))
        ((and (eq operation :completion) (member (head form) *elements* :test #'equal))
         (choices text node (attributes (head form)) "HTML attribute"))))))

(defmethod diagnostics ((provider spinneret) uri text)
  (loop for form in (nodes text) for tag = (head form)
        when (and tag (closed-p form) (member tag *elements* :test #'equal) (html-p form))
          append
            (let ((parent (head (parent form))) (first (argument form 0)))
              (cond
                ((and (equal tag ":img") (not (option form ":alt"))
                      (not (option form ":attrs")) (not (option form ":aria-hidden")))
                 (list (issue "Spinneret" "missing-alt" text first
                              "Give the image :alt text, or :alt \"\" for a decorative image.")))
                ((or (and (member tag '(":a" ":button") :test #'equal)
                          (inside (parent form) ":a" ":button"))
                     (and (equal tag ":form") (inside (parent form) ":form"))
                     (and (equal parent ":p") (member tag '(":div" ":p" ":ul" ":ol" ":table")
                                                      :test #'equal))
                     (and (member parent '(":ul" ":ol") :test #'equal)
                          (not (member tag '(":li" ":script") :test #'equal))))
                 (list (issue "Spinneret" "invalid-nesting" text first
                              "Check the HTML nesting of ~A inside ~A." tag parent)))))))

(register-extension "spinneret" 'spinneret)
