#lang racket/base
;; Rich text (rally-text/rich-text.rkt, rally #363), for Rally's own modules, as text-lib.rkt is for the rest of the text
;; model.
;; The items of all lists at once (lists.rkt) are only for these: a program asks for one paragraph's.
(require "../../../rally-text/rich-text.rkt" (only-in "../../../rally-text/lists.rkt" list-items text-list-item list-item-level list-item-number list-item-label list-item-differences list-items-moved?)
         (only-in "../../../rally-text/state.rkt" state-document transaction-document-change document-change-effects))
(provide (all-from-out "../../../rally-text/rich-text.rkt") list-items text-list-item list-item-level list-item-number list-item-label list-item-differences list-items-moved?
         state-document transaction-document-change document-change-effects)
