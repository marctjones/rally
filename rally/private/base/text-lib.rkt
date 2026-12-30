#lang racket/base
;; The text model (rally-text/, #122), for Rally's own modules: without the contracts that rally-text/main.rkt adds for a program (#465).
(require "../../../rally-text/model.rkt" (only-in "../../../rally-text/state.rkt" transaction-with-annotation state-field-named) (only-in "../../../rally-text/rope.rkt" rope-for-each-chunk) (only-in "../../../rally-text/changes.rkt" changes-ranges)
         (only-in "../../../rally-text/properties.rkt" property-set-differences property-set-of-key) (only-in "../../../rally-text/decorations.rkt" decoration-set-differences)
         (only-in (submod "../../../rally-text/data-changes.rkt" for-work) keyed-change-of-many keyed-change-paths)
         (only-in "../../../rally-text/tables.rkt" tables-follow text-table-row-count text-table-row-place)
         (only-in "../../../rally-text/table-look.rkt" text-table-lines text-table-margins text-table-line text-table-lines-said? text-table-row-lines-said? text-table-heading-rows
                  text-table-row-height text-table-cell-margins text-table-cell-place text-table-indent text-table-align))
(provide (all-from-out "../../../rally-text/model.rkt") transaction-with-annotation state-field-named rope-for-each-chunk changes-ranges property-set-differences property-set-of-key decoration-set-differences keyed-change-of-many keyed-change-paths
         tables-follow text-table-row-count text-table-row-place
         text-table-lines text-table-margins text-table-line text-table-lines-said? text-table-row-lines-said? text-table-heading-rows
         text-table-row-height text-table-cell-margins text-table-cell-place text-table-indent text-table-align)
