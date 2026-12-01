(include ../shared-configuration.sexp)

(templates base.template.v machine.template.v base.template.html machine.template.html)

;; Copy a function polymorphic in a union's type parameter at up to three types (2 by default).
(polymorphic-function-max-copies 3)
