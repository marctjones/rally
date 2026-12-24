#lang racket/base
;; The program that runs in a place of its own for the gallery's page of views as data (described.rkt). It loads
;; nothing that draws: it sends descriptions and gets events.
(require racket/contract/base racket/match racket/place "../../rally/private/description/describe.rkt")
(provide (contract-out [main (-> place-channel? any)]))

;; notes: a shared-text, which the person and this program both edit. cells: what was typed in the sheet, (cons row column) -> text;
;; held: the last edit of the sheet that is in them.
(struct state (pressed worked notes cells held))
(define start (state 0 0 (shared-text "Type here, also while this program is at work.\nTODO: read it back\n") (hash) 0))

;; blocks: the cells to send this time. Those sent before stay.
(define (view s [blocks '()])
  (match-define (state pressed worked notes _ held) s)
  (define text (shared-text-string notes))
  (column/data #:gap 8
    (row/data #:gap 6
              (button/data "Press" #:key 'press #:action 'press)
              (button/data "Work for a second" #:key 'work #:action 'work)
              (button/data "Sign" #:key 'sign #:action 'sign))
    (text/data (format "Pressed ~a times" pressed) #:key 'pressed)
    (text/data (format "Worked ~a times" worked) #:key 'worked)
    (editor/data text #:key 'notes #:name "Notes" #:version (shared-text-version notes) #:edit (shared-text-held notes)
                 #:styles (for/list ([m (in-list (regexp-match-positions* #rx"TODO" text))]) (list (car m) (cdr m) 'strong))
                 #:line-numbers? #t #:lines 5 #:on-change 'typed)
    (text/data (format "~a characters here" (string-length text)) #:key 'length)
    (grid/data blocks #:key 'sheet #:name "Sheet" #:rows rows #:columns 4 #:column-names '("Item" "Price" "Pieces" "Total") #:edit held
               #:column-width 90 #:min-height 150 #:grow 1 #:on-need 'need #:on-edit 'filled)))

(define rows 100000)
(define (cell-at s r c)
  (define (number c) (or (string->number (text-at s r c)) 0))
  (case c
    [(3) (cell-data (number->string (* (number 1) (number 2))) #:align 'end #:style (hasheq 'weight 'bold) #:editable? #f)]
    [(1 2) (cell-data (text-at s r c) #:align 'end)]
    [else (text-at s r c)]))
(define (text-at s r c)
  (hash-ref (state-cells s) (cons r c)
            (lambda () (case c [(0) (format "Item ~a" (add1 r))] [(1) (number->string (add1 (modulo r 7)))] [else "2"]))))
(define (block s top left bottom right)
  (list top left (for/list ([r (in-range top (add1 bottom))]) (for/list ([c (in-range left (add1 right))]) (cell-at s r c)))))

;; s with the edits of an event, and the totals to send again: no more rows of them than a view shows at once.
(define (filled s e)
  (match-define (cells-edited _ number edits) e)
  (define s*
    (struct-copy state s [held number]
                 [cells (for*/fold ([cells (state-cells s)]) ([edit (in-list edits)] #:do [(match-define (list (list top left bottom right) text) edit)]
                                                              [r (in-range top (add1 bottom))] [c (in-range left (add1 (min right 2)))])
                          (hash-set cells (cons r c) text))]))
  (values s* (for/list ([edit (in-list edits)])
               (match-define (list (list top _ bottom _) _) edit)
               (block s* top 3 (min bottom (+ top 200)) 3))))

(define (work!)
  (define end (+ (current-inexact-milliseconds) 1000))
  (let loop () (when (< (current-inexact-milliseconds) end) (loop))))

(define (main ch)
  (let loop ([s start] [blocks '()])
    (place-channel-put ch (view s blocks))
    (match (place-channel-get ch)
      [(view-event 'press _ _) (loop (struct-copy state s [pressed (add1 (state-pressed s))]) '())]
      [(view-event 'work _ _) (work!) (loop (struct-copy state s [worked (add1 (state-worked s))]) '())]
      [(view-event 'typed _ edit) (loop (struct-copy state s [notes (shared-text-take (state-notes s) edit)]) '())]
      ;; a change of this program's own, which Undo in the view leaves alone
      [(view-event 'sign _ _)
       (loop (struct-copy state s [notes (shared-text-change (state-notes s) (string-append (shared-text-string (state-notes s)) "Signed\n"))]) '())]
      [(view-event 'need _ (list top left bottom right)) (loop s (list (block s top left bottom right)))]
      [(view-event 'filled _ edits) (let-values ([(s blocks) (filled s edits)]) (loop s blocks))]
      [_ (loop s '())])))
