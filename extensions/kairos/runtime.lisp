(in-package :cl-user)

(defmethod sextant.runtime:inspect-fields ((object kairos/datom:datom))
  (list (cons "Entity" (kairos/datom:datom-e object))
        (cons "Attribute" (kairos/datom:datom-a object))
        (cons "Value" (kairos/datom:datom-v object))
        (cons "Transaction" (kairos/datom:datom-tx object))
        (cons "Operation" (if (kairos/datom:datom-added-p object) :assert :retract))))
