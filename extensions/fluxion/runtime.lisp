(in-package :cl-user)

(dolist (operator '("defaction" "fx:defaction" "fluxion:defaction" "fluxion.components:defaction"))
  (sextant.runtime:register-binding-form operator 3))

(defmethod sextant.runtime:inspect-fields ((component fluxion.components:component))
  (list* (cons "Component ID" (slot-value component 'fluxion.components::id))
         (cons "Needs render" (slot-value component 'fluxion.components::dirty-p))
         (cons "Child components" (slot-value component 'fluxion.components::children))
         (call-next-method)))
