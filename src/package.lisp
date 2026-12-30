(uiop:define-package :lem-templates
  (:use :cl :lem)
  (:documentation "Short words that become whole pieces of text, with places to fill in.")
  (:export #:*directories* #:*variables*
           #:templates-mode #:template-insert #:template-new #:template-edit #:template-reload
           #:insert-template #:field-attribute))
