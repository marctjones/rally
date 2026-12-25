#lang racket/base
;; Rich text (rally-text/rich-text.rkt, rally #363), for Rally's own modules, as text-lib.rkt is for the rest of the text
;; model.
(require "../../../rally-text/rich-text.rkt" (only-in "../../../rally-text/state.rkt" state-document transaction-document-change document-change-effects))
(provide (all-from-out "../../../rally-text/rich-text.rkt") state-document transaction-document-change document-change-effects)
