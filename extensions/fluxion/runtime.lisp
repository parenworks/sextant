(in-package :cl-user)

(defmethod sextant.runtime:inspect-fields ((component fluxion.components:component))
  (list* (cons "Component ID" (slot-value component 'fluxion.components::id))
         (cons "Needs render" (slot-value component 'fluxion.components::dirty-p))
         (cons "Child components" (slot-value component 'fluxion.components::children))
         (call-next-method)))
