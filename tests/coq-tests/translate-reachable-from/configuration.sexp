(include ../shared-configuration.sexp)

(templates base.template.v machine.template.v base.template.html machine.template.html)

;; Only what step reaches is translated: classify, classify_all and unused_threshold are not
(translate-reachable-from step)

(exclude (as-no-op trace))
