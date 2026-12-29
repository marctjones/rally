#lang racket/base
;; rally-text's names, unchecked, for Rally's own modules; a program gets them from main.rkt, with contracts.
;;
;; rally-text: a text model for editors, pure and with no GUI dependency; it needs only racket/base's libraries. Layer 1, text storage (rope.rkt); layer 2, change sets (changes.rkt),
;; with markers, selections (markers.rkt) and the undo tree (history.rkt) mapped through them;
;; layer 3, text properties (properties.rkt) and decorations (decorations.rkt) on an interval tree
;; (rangeset.rkt); layer 4, editor states and transactions (state.rkt), and several selections as pure operations
;; on them (multi.rkt). Styled text (styled-text.rkt) gives text properties the names of the common styles, and html.rkt and
;; rtf.rkt take it to and from what other programs copy, once that is asked for (exchange.rkt). Beside them, the boundaries a caret may stop at (graphemes.rkt), and finding and
;; replacing (search.rkt). Paragraphs with attributes and tables are in rich-text.rkt, which rally/text and rally/editor give beside this module. data-changes.rkt has the kinds of change for undo of lists, hashes and whole values.
(require "rope.rkt" "change.rkt" "changes.rkt" "data-changes.rkt" "markers.rkt" "history.rkt" "properties.rkt" "decorations.rkt" "state.rkt" "multi.rkt" "graphemes.rkt" "search.rkt"
         "styled-text.rkt" "exchange.rkt"
         (only-in "document-changes.rkt" change-places)
         (only-in "rangeset.rkt" ent ent? ent-from ent-to ent-value rangeset? empty-rangeset list->rangeset sorted-list->rangeset rangeset->list
                  rangeset-map rangeset-overlapping rangeset-remove-starting rangeset-insert rangeset-at))
(provide (except-out (all-from-out "changes.rkt") prop:mapped changes-compose-undo changes-alike? changes/any changes-invert/slice
                     changes-plain changes-ranges changes-replaced-from? changes-replaced-to? changes-same-shape? text-string-max)   ; for undo's own use
         (except-out (all-from-out "change.rkt") prop:completed change-completed prop:named-as change-named-as)
         (except-out (all-from-out "rope.rkt") rope-for-each-chunk     ; it hands out a text's own bytes
                     rope-slice rope-put)
         (except-out (all-from-out "properties.rkt" "decorations.rkt") property-set-differences property-set-of-key decoration-set-differences)     ; for a text's layout
         (all-from-out "data-changes.rkt" "markers.rkt"
                       "history.rkt" "multi.rkt" "graphemes.rkt" "search.rkt" "exchange.rkt")
         (except-out (all-from-out "state.rkt")   ; for rich-text.rkt
                     transaction-with-annotation state-document transaction-document-change document-change-effects transaction-with-changes
                     property-effect? transaction-moves-history? state-field-named)
         (except-out (all-from-out "styled-text.rkt") styled-text-lines)   ; the writers' own
         change-places
         ;; the interval tree, for a client's own disjoint runs (the engine's text-style runs, #698)
         ent ent? ent-from ent-to ent-value rangeset? empty-rangeset list->rangeset sorted-list->rangeset rangeset->list
         rangeset-map rangeset-overlapping rangeset-remove-starting rangeset-insert rangeset-at)
