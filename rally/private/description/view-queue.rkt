#lang racket/base
;; The descriptions of a view that wait to be drawn (layer 4; docs/DESIGN.md §11, C3; rally #407). An author may send them faster
;; than they can be, so what waits is bounded: `most` of them, and so much in them. Past that the two oldest become one.
;;
;; A description says all there is to say, so a later one stands for those before it, but for two things:
;;   the cells of a described grid come in blocks that add up. The later description gets the blocks of the earlier one, and of two
;;   for the same place it keeps the later. When that is more than a description may hold, the oldest blocks go, and the grid is
;;   told ('lost), which asks for them again if they are needed;
;;   an editor or a grid of an older version does not take the place of a newer one.
;; What a field was answered can be passed over by this, once more than `most` wait: then only the last counts.
(require racket/list "../tree/view-values.rkt" "view-kinds.rkt")
(provide most most-weight empty-queue queue-add queue-list joined adds-up? older? continues?)

(define most 20)
(define most-weight 2500000)          ; two that hold as much as they may
(define empty-queue '())              ; newest first
(define (queue-list q) (reverse q))
(define (queue-add q c)
  (let shorten ([q (cons c q)])
    (if (and (pair? (cdr q)) (or (> (length q) most) (> (for/sum ([c (in-list q)]) (checked-weight c)) most-weight)))
        (let-values ([(newer oldest) (split-at-right q 2)]) (shorten (append newer (list (joined (second oldest) (first oldest))))))
        q)))
(define (joined old new)
  (define v (join (checked-view old) (checked-view new)))
  (checked v (max (checked-weight new) (weight-of v))))

;; ---- two descriptions, and what continues what ------------------------------------------------------------

(define (given v name [default #f]) (hash-ref (description-properties v) name default))
;; Whether what v leaves out may have been in the one before it. v may be anything, as yet unchecked.
(define (adds-up? v)
  (and (description? v)
       (or (and (memq (description-kind v) '(editor grid)) #t)
           (and (list? (description-children v)) (ormap adds-up? (description-children v))))))
;; Whether b continues the element made for a: the same kind and key, and the same kind of field or text.
(define (continues? a b)
  (and (eq? (description-kind a) (description-kind b)) (equal? (description-key a) (description-key b))
       (case (description-kind a)
         [(field) (eq? (given a 'kind 'text) (given b 'kind 'text))]
         [(editor) (eq? (not (given a 'properties)) (not (given b 'properties)))]     ; a rich text or a plain one
         [else #t])))
;; Whether b, which continues a, is of an older version than a: it came late, and says nothing.
(define (older? a b)
  (case (description-kind b)
    [(editor grid) (let ([was (given a 'version)] [now (given b 'version)]) (and was now (< now was)))]
    [else #f]))

(define (join a b)
  (cond
    [(eq? a b) b]
    [(not (continues? a b)) b]
    [(older? a b) a]
    [(eq? (description-kind b) 'grid) (join-grids a b)]
    [(null? (description-children b)) b]
    [else
     ;; the children as they are matched when they are drawn: by key, and those without one in their order
     (define by-key (for/hash ([c (in-list (description-children a))] #:when (description-key c)) (values (description-key c) c)))
     (define children
       (for/fold ([acc '()] [unkeyed (filter (lambda (c) (not (description-key c))) (description-children a))] #:result (reverse acc))
                 ([c (in-list (description-children b))])
         (define key (description-key c))
         (define was (if key (hash-ref by-key key #f) (and (pair? unkeyed) (car unkeyed))))
         (values (cons (if was (join was c) c) acc) (if (or key (null? unkeyed)) unkeyed (cdr unkeyed)))))
     (struct-copy description b [children children])]))

;; 'earlier: what came before b's own cells, oldest first, as (edit . blocks): the last edit that each description held, since an
;; edit goes into the cells when it is held and before the blocks that came with that.
(define (join-grids a b)
  (define props (description-properties b))
  (define same? (= (given a 'version 0) (given b 'version 0)))
  (define own (given b 'cells '()))
  (define all (if same? (append (given a 'earlier '()) (list (cons (given a 'edit 0) (given a 'cells '())))) '()))
  (define-values (earlier lost?)
    (for*/fold ([kept '()] [later (map area-of own)] [cells (cells-in own)] [letters (letters-in own)] [lost? #f] #:result (values kept lost?))
               ([part (in-list (reverse all))])
      (define-values (blocks later* cells* letters* lost*?)
        (for/fold ([blocks '()] [later later] [cells cells] [letters letters] [lost? lost?])
                  ([block (in-list (reverse (cdr part)))]
                   #:unless (covered? (area-of block) later))
          (define n (+ cells (cells-in (list block)))) (define m (+ letters (letters-in (list block))))
          (if (and (<= n (limit 'cells)) (<= m (limit 'characters)) (< (length later) (limit 'blocks)))
              (values (cons block blocks) (cons (area-of block) later) n m lost?)
              (values blocks later cells letters #t))))
      (values (cons (cons (car part) blocks) kept) later* cells* letters* lost*?)))
  ;; the edits held are cumulative: a part left with no blocks says nothing that b's own does not
  (define parts (filter (lambda (p) (pair? (cdr p))) earlier))
  (struct-copy description b
               [properties (let ([h (if (null? parts) props (hash-set props 'earlier parts))])
                             (if (or lost? (and same? (given a 'lost))) (hash-set h 'lost #t) h))]))
(define (limit what) (hash-ref description-limits what))
;; Where a block is, and whether its rows are all as long.
(struct area (top left bottom right full?))
(define (area-of block)
  (define lines (caddr block))
  (define lengths (map length lines))
  (define wide (apply max 0 lengths))
  (area (car block) (cadr block) (+ (car block) (length lines)) (+ (cadr block) wide) (andmap (lambda (n) (= n wide)) lengths)))
;; Whether a later block has every cell of this one.
(define (covered? a later)
  (for/or ([l (in-list later)])
    (and (area-full? l) (<= (area-top l) (area-top a)) (<= (area-bottom a) (area-bottom l))
         (<= (area-left l) (area-left a)) (<= (area-right a) (area-right l)))))
(define (cells-in blocks) (for*/sum ([b (in-list blocks)] [line (in-list (caddr b))]) (length line)))
(define (letters-in blocks)
  (for*/sum ([b (in-list blocks)] [line (in-list (caddr b))] [c (in-list line)]) (string-length (if (string? c) c (cell-data-text c)))))

(define (weight-of v)
  (+ (case (description-kind v)
       [(editor) (+ (string-length (given v 'text "")) (length (given v 'styles '())) (length (or (given v 'properties) '())))]
       [(grid) (for/sum ([blocks (in-list (cons (given v 'cells '()) (map cdr (given v 'earlier '()))))]) (+ (cells-in blocks) (letters-in blocks)))]
       [else 0])
     (for/sum ([c (in-list (description-children v))]) (weight-of c))))
