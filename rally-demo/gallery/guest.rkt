#lang racket/base
;; The program that runs in a place of its own for the gallery's page of views as data (described.rkt). It loads
;; nothing that draws: it sends descriptions and gets events.
(require racket/contract/base racket/list racket/match racket/place "../../rally/private/description/describe.rkt")
(provide (contract-out [main (-> place-channel? any)]))

;; notes: a shared-text, which the person and this program both edit. cells: what was typed in the sheet, (cons row column) -> text, by
;; the columns as they were at first; rows: how many it has; held: the last edit of the sheet that is in them. orders: a version of the sheet ->
;; which column is shown where, the current one's version first; past and future: what Undo and Redo give, each a kept, the newest first.
(struct state (pressed worked notes cells rows held orders past future))
(struct kept (text properties cells rows typing?))
(define start-text "Type here, also while this program is at work.\nTODO: read it back\nTea\n3\n\nCake\n12\n\n\n")
(define (breaks-of text) (for/list ([ch (in-string text)] [i (in-naturals)] #:when (char=? ch #\newline)) i))
;; the last lines are a table of two rows: what a break ends is a property of it
(define start-properties
  (cons '(0 4 bold #t) (for/list ([i (in-list (list-tail (breaks-of start-text) 2))] [ends '(cell cell row cell cell row table)]) (list i (add1 i) 'ends ends))))
(define start (state 0 0 (shared-text start-text #:properties start-properties) (hash) 100000 0 '((0 . (0 1 2 3))) '() '()))

(define (order-now s) (cdar (state-orders s)))
(define (order-of s version) (cdr (or (assv version (state-orders s)) (car (state-orders s)))))

;; blocks: the cells to send this time. Those sent before stay.
(define (view s [blocks '()])
  (match-define (state pressed worked notes _ rows held orders past future) s)
  (define text (shared-text-string notes))
  (column/data #:gap 8
    (row/data #:gap 6
              (button/data "Press" #:key 'press #:action 'press)
              (button/data "Work for a second" #:key 'work #:action 'work)
              (button/data "Sign" #:key 'sign #:action 'sign)
              ;; one history of the notes and the sheet, which this program keeps
              (button/data "Undo" #:key 'undo #:action 'undo-last #:enabled? (pair? past))
              (button/data "Redo" #:key 'redo #:action 'redo-last #:enabled? (pair? future)))
    (text/data (format "Pressed ~a times" pressed) #:key 'pressed)
    (text/data (format "Worked ~a times" worked) #:key 'worked)
    (editor/data text #:key 'notes #:name "Notes" #:version (shared-text-version notes) #:edit (shared-text-held notes)
                 #:properties (shared-text-properties notes) #:styled? #t
                 #:styles (for/list ([m (in-list (regexp-match-positions* #rx"TODO" text))]) (list (car m) (cdr m) 'strong))
                 #:line-numbers? #t #:lines 7 #:on-change 'typed
                 #:on-undo 'history #:can-undo? (pair? past) #:can-redo? (pair? future))
    (text/data (format "~a characters here" (string-length text)) #:key 'length)
    (grid/data blocks #:key 'sheet #:name "Sheet" #:rows rows #:columns 4 #:version (caar orders) #:edit held
               #:column-names (for/list ([c (in-list (order-now s))]) (list-ref '("Item" "Price" "Pieces" "Total") c))
               #:merges (list (list 5 (index-of (order-now s) 0) 6 (index-of (order-now s) 0)))
               #:column-width 90 #:min-height 150 #:grow 1 #:on-need 'need #:on-edit 'filled #:new-rows? #t #:on-column-move 'moved
               #:drag-cells (row-drag-description 'cells) #:drop-cells (drop-description 'dropped '((value cells) text) #:places '(on)))))

(define (cell-at s r at)
  (define (number c) (or (string->number (text-at s r c)) 0))
  (define c (list-ref (order-now s) at))
  (case c
    [(3) (cell-data (number->string (* (number 1) (number 2))) #:align 'end #:style (hasheq 'weight 'bold) #:editable? #f)]
    [(1 2) (cell-data (text-at s r c) #:align 'end)]
    [else (text-at s r c)]))
(define (text-at s r c)
  (hash-ref (state-cells s) (cons r c)
            (lambda ()
              (cond [(>= r (state-rows start)) ""]
                    [else (case c [(0) (format "Item ~a" (add1 r))] [(1) (number->string (add1 (modulo r 7)))] [else "2"])]))))
(define (block s top left bottom right)
  (list top left (for/list ([r (in-range top (add1 bottom))]) (for/list ([c (in-range left (add1 right))]) (cell-at s r c)))))
;; all of those rows, but no more of them than a view shows at once
(define (rows-again s top bottom) (block s top 0 (min bottom (+ top 200) (sub1 (state-rows s))) 3))

;; s with text put in the cells of a range, which are of the version they were edited in. A row after the last is a new one.
(define (put s order top left bottom right text)
  (for*/fold ([s s]) ([r (in-range top (add1 bottom))] [at (in-range left (add1 right))])
    (define c (list-ref order at))
    (if (= c 3) s (struct-copy state s [cells (hash-set (state-cells s) (cons r c) text)] [rows (max (state-rows s) (add1 r))]))))
;; s with the edits of an event, and the rows to send again, for their totals.
(define (filled s e)
  (match-define (cells-edited version number edits) e)
  (define s*
    (for/fold ([s (struct-copy state (remembered s) [held number])]) ([edit (in-list edits)])
      (match-define (list (list top left bottom right) text) edit)
      (put s (order-of s version) top left bottom right text)))
  (values s* (for/list ([edit (in-list edits)])
               (match-define (list (list top _ bottom _) _) edit)
               (rows-again s* top bottom))))
;; Cells dragged onto others, or a text from anywhere.
(define (dropped-in s e)
  (match-define (cells-dropped version _ form value action (list 'cell row column)) e)
  (define order (order-of s version))
  (define s0 (remembered s))
  (cond
    [(eq? form 'text) (define s* (put s0 order row column row column value)) (values s* (list (rows-again s* row row)))]
    [else
     (match-define (list _ from-version _ (list top left bottom right)) value)
     (define from (order-of s from-version))
     (define texts (for*/list ([r (in-range top (add1 bottom))] [c (in-range left (add1 right))]) (list (- r top) (- c left) (text-at s r (list-ref from c)))))
     (define emptied (if (eq? action 'move) (put s0 from top left bottom right "") s0))
     (define s* (for/fold ([s emptied]) ([t (in-list texts)] #:when (< (+ column (second t)) 4))
                  (put s order (+ row (first t)) (+ column (second t)) (+ row (first t)) (+ column (second t)) (third t))))
     (values s* (list (rows-again s* top bottom) (rows-again s* row (+ row (- bottom top)))))]))
;; The sheet's columns first to last put before another: a new version, since every cell is elsewhere.
(define (moved s e)
  (match-define (columns-moved version number first last before) e)
  (define-values (order goes) (values (order-of s version) (lambda (c) (<= first c last))))
  (define cs (for/list ([c (in-list order)] [i (in-naturals)] #:when (goes i)) c))
  (define (others in?) (for/list ([c (in-list order)] [i (in-naturals)] #:when (and (not (goes i)) (in? i))) c))
  (struct-copy state s [held number]
               [orders (cons (cons (add1 (caar (state-orders s))) (append (others (lambda (i) (< i before))) cs (others (lambda (i) (>= i before))))) (state-orders s))]))

;; ---- one history of both ----------------------------------------------------------------------------------

(define (now s typing?) (kept (shared-text-string (state-notes s)) (shared-text-properties (state-notes s)) (state-cells s) (state-rows s) typing?))
;; s before a change: typing in the notes that goes on is one step.
(define (remembered s #:typing? [typing? #f])
  (define past (state-past s))
  (if (and typing? (pair? past) (kept-typing? (car past)) (null? (state-future s)))
      s
      (struct-copy state s [past (cons (now s typing?) past)] [future '()])))
(define (history-moved s which)
  (define-values (from to) (if (eq? which 'undo) (values (state-past s) (state-future s)) (values (state-future s) (state-past s))))
  (cond
    [(null? from) s]
    [else
     (match-define (kept text properties cells rows _) (car from))
     (define-values (rest* to*) (values (cdr from) (cons (now s #f) to)))
     (define-values (past future) (if (eq? which 'undo) (values rest* to*) (values to* rest*)))
     ;; a new version of the sheet, so that the grid asks for its cells
     (struct-copy state s [notes (shared-text-change (state-notes s) text #:properties properties)] [cells cells] [rows rows] [past past] [future future]
                  [orders (cons (cons (add1 (caar (state-orders s))) (order-now s)) (state-orders s))])]))

(define (work!)
  (define end (+ (current-inexact-milliseconds) 1000))
  (let loop () (when (< (current-inexact-milliseconds) end) (loop))))

(define (main ch)
  (let loop ([s start] [blocks '()])
    (place-channel-put ch (view s blocks))
    (match (place-channel-get ch)
      [(view-event 'press _ _) (loop (struct-copy state s [pressed (add1 (state-pressed s))]) '())]
      [(view-event 'work _ _) (work!) (loop (struct-copy state s [worked (add1 (state-worked s))]) '())]
      [(view-event 'typed _ edit) (loop (struct-copy state (remembered s #:typing? #t) [notes (shared-text-take (state-notes s) edit)]) '())]
      [(view-event 'history _ which) (loop (history-moved s which) '())]
      [(view-event 'undo-last _ _) (loop (history-moved s 'undo) '())]
      [(view-event 'redo-last _ _) (loop (history-moved s 'redo) '())]
      [(view-event 'sign _ _)
       (loop (struct-copy state (remembered s) [notes (shared-text-change (state-notes s) (string-append (shared-text-string (state-notes s)) "Signed\n"))]) '())]
      [(view-event 'need _ (list top left bottom right)) (loop s (list (block s top left (min bottom (sub1 (state-rows s))) right)))]
      [(view-event 'filled _ edits) (let-values ([(s blocks) (filled s edits)]) (loop s blocks))]
      [(view-event 'dropped _ d) (let-values ([(s blocks) (dropped-in s d)]) (loop s blocks))]
      [(view-event 'moved _ m) (loop (moved s m) '())]
      [_ (loop s '())])))
