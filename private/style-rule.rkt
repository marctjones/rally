#lang racket/base
;; One rule of an element style, as data (layer 0). style.rkt makes and applies them; theme.rkt checks their names.
(provide style-rule? style-rule-states style-rule-part style-rule-class style-rule-values rule-of)

;; states: every one must be among the element's; part: #f matches the element itself;
;; class: #f matches any style class. values: a hasheq of property -> value.
(struct style-rule (states part class values) #:transparent #:constructor-name rule-of #:omit-define-syntaxes)
