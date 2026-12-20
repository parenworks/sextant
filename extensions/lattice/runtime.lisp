(in-package :cl-user)

(defmethod sextant.runtime:inspect-fields ((cell fluxion.cells:cell))
  ;; Do not call CELL-VALUE: a read may record a dependency or force recomputation.
  (list* (cons "Cached value" (slot-value cell 'fluxion.cells::value))
         (cons "Version" (slot-value cell 'fluxion.cells::version))
         (cons "Watchers" (slot-value cell 'fluxion.cells::watchers))
         (call-next-method)))

(defmethod sextant.runtime:inspect-fields ((cell fluxion.cells:computed-cell))
  (cons (cons "Inputs" (slot-value cell 'fluxion.cells::dependencies)) (call-next-method)))
