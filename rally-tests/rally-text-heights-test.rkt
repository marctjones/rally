#lang racket/base
;; The heights of a long text (flow-heights.rkt, block-index.rkt; rally #467): every row is in exactly one block, and after any edits
;; the index says what laying the text out afresh says.
(require rackunit racket/list racket/string "../rally/private/base/text-lib.rkt" "../rally/private/base/rich-text.rkt" "../rally/private/mechanisms/text-flow.rkt"
         "../rally/private/mechanisms/flow-heights.rkt" "../rally/private/mechanisms/block-index.rkt" "../rally/private/drawing/text-style.rkt"
         "../rally/private/drawing/font.rkt" "../rally/private/tree/text-decoration.rkt" "../rally/private/theme/default.rkt" "../rally/private/host/headless.rkt"
         "../rally/private/base/geom.rkt" "../rally/private/tree/element.rkt" "../rally/private/elements/button.rkt" "../rally/private/elements/text.rkt")

(define plain (font #:size 14 #:family 'sans-serif))
(define (flow-of d sources #:width [w 200] #:view-size [view-size (lambda (v) (values 40 30))])
  (make-text-flow (rich-text-rope d) #:theme light-theme #:font plain #:ink "black" #:width w #:properties (rich-text-properties d) #:view-size view-size
                  #:sources (append (list (styled-text-source (rich-text-properties d)) (paragraph-source (rich-text-properties d))) sources)))
(define (doc s) (rich-text (string->rope s) empty-property-set))
(define (rows f) (let loop ([r (flow-top-row f 0)]) (if r (cons r (loop (flow-row-after f r))) '())))
(define (whole f) (define h (make-flow-heights f)) (heights-measure! h (lambda () #f)) h)
(define (parts h) (index-parts (flow-heights-index h)))
;; what a block says, apart from which laying out it is of
(define (told m) (list (measured-chars m) (measured-breaks m) (measured-rows m) (measured-height m) (measured-joined? m) (and (measured-table m) #t)))

;; ---- the index alone ----------------------------------------------------------------------------------

(test-case "the index is balanced and sums what is in it, after any splices, and what is left of a cut block is a gap"
  (random-seed 467)
  (define (a-block) (measured (add1 (random 9)) (random 2) (add1 (random 3)) (random 50) (zero? (random 4)) #f '() 0))
  (define (spread l) (append* (for/list ([p l]) (for/list ([i (if (gap? p) (gap-chars p) (measured-chars p))]) (cons p i)))))   ; a place each
  (for ([_ 40])
    (define ix
      (for/fold ([ix (index-of-gap 30)]) ([step 40])
        (define n (sums-chars (index-sums ix)))
        (define a (random (add1 n))) (define b (min n (+ a (random 12))))
        (define new (for/list ([_ (random 4)]) (if (zero? (random 4)) (gap (add1 (random 5))) (a-block))))
        (cond
          [(and (null? new) (= 0 a) (= b n)) ix]
          [else
           (define before (spread (map cdr (index-parts ix))))
           (define ix* (index-splice ix a b new))
           (check-equal? (index-invariant-errors ix*) '())
           (define after (spread (map cdr (index-parts ix*))))
           (define added (length (spread new)))
           (check-equal? (length after) (+ (- n (- b a)) added))
           ;; what lies wholly outside is as it was; the places of a block that was cut are in a gap
           (for ([p (in-list after)] [i (in-naturals)] #:unless (<= a i (+ a added -1)))
             (define was (list-ref before (if (< i a) i (+ (- i a added) b))))
             (check-true (or (gap? (car p)) (equal? p was))))
           (define all (map cdr (index-parts ix*)))
           (check-equal? (sums-height (index-sums ix*)) (for/sum ([p all] #:when (measured? p)) (measured-height p)))
           (define unsure (for/first ([p (index-parts ix*)] #:when (gap? (cdr p))) (car p)))
           (check-equal? (index-first-unsure ix* 0 0) unsure)
           ix*])))
    (void)))

(test-case "a stretch is widened to the blocks that touch it, and to those joined to them"
  (define (block n [joined? #f]) (measured n 1 1 10 joined? #f '() 0))
  (define ix (index-splice (index-of-gap 1) 0 1 (list (block 5) (block 5 #t) (block 5 #t) (block 5) (block 5) (gap 5) (block 5))))
  (define (touched a b) (call-with-values (lambda () (index-touched ix a b)) list))
  (check-equal? (touched 2 2) '(0 5))
  (check-equal? (touched 5 5) '(0 20) "at an edge both sides")
  (check-equal? (touched 12 12) '(5 20))
  (check-equal? (touched 22 23) '(20 25))
  (check-equal? (touched 27 28) '(27 28) "in a gap no more than itself"))

;; ---- against laying out afresh ------------------------------------------------------------------------

(define words '#("lorem" "ipsum" "dolor" "sit" "amet" "consectetur" "a" "\u05E9\u05DC\u05D5\u05DD" "e\u0301t"))
(define (some-text)
  (string-append* (for/list ([_ (random 14)]) (if (zero? (random 5)) (list-ref '("\n" "\n\n" "\r\n" "\t") (random 4)) (string-append (vector-ref words (random (vector-length words))) " ")))))
(define (applied d change) (if change (let-values ([(d* _back) (change-apply change d)]) (values d* #f)) (values d #f)))
(define (put-property d from to key value)
  (rich-text (rich-text-rope d) (if value (property-set-put (rich-text-properties d) from to key value) (property-set-remove (rich-text-properties d) from to key))))
(define (first-of proc . args) (call-with-values (lambda () (apply proc args)) (lambda l (car l))))
;; -> the document after some edit, and the change set that says so, or #f where the next flow has to find it out
(define (random-edit d)
  (define t (rich-text-rope d)) (define n (rope-length t))
  (define at (random (add1 n)))
  (define table (text-table-at d at))
  (define (plain-edit from to s)
    (define c (changes n (list (list from to s))))
    (values (rich-text (changes-apply c t) (property-set-map (rich-text-properties d) c)) (and (zero? (random 2)) c)))
  (define (by proc . args) (applied d (with-handlers ([exn:fail:contract? (lambda (e) #f)]) (apply first-of proc args))))
  (case (random 12)
    [(0 1 2) (plain-edit at at (some-text))]
    [(3) (plain-edit at (min n (+ at (random 25))) (some-text))]
    [(4) (plain-edit at (min n (+ at (random 60))) "")]
    [(5) (define end (rope-line-end t (rope-offset->line t at)))      ; what a line break says, of a paragraph
         (if (< end n)
             (values (put-property d end (add1 end) (list-ref '(space-before indent-start list-level align) (random 4))
                                   (list-ref '(#f 7 30 1) (random 4))) #f)
             (values d #f))]
    [(6) (define to (min n (+ at (random 80)))) (values (if (< at to) (put-property d at to (list-ref '(bold heading link italic) (random 4)) (list-ref '(1 #f 2) (random 3))) d) #f)]
    [(7) (if table (by insert-table-row d at (list-ref '(above below) (random 2)))
             (by insert-table d at (table-text (for/list ([_ (add1 (random 3))]) (for/list ([_ 2]) (some-words))) #:column-widths (and (zero? (random 2)) '(60 #f)))))]
    [(8) (if table (by delete-table-row d at) (plain-edit at at "\n"))]
    [(9) (if table (by (if (zero? (random 2)) insert-table-column delete-table-column) d at 'after) (plain-edit at at "x"))]
    [(10) (if table
              (let* ([cells (append-map text-table-row-cells (text-table-rows table))] [c (list-ref cells (random (length cells)))])
                (by merge-table-cells d at (text-table-cell-from c)))
              (values d #f))]
    [else ;; what a break says, whatever comes of it: a table that is torn, or two that become one
     (define end (rope-line-end t (rope-offset->line t at)))
     (if (< end n) (values (put-property d end (add1 end) 'ends (list-ref '(#f cell row table) (random 4))) #f) (values d #f))]))
(define (some-words) (string-trim (string-replace (string-replace (some-text) "\n" " ") "\r" "")))
(define (random-decorations n)
  (decoration-set
   (filter values
           (for/list ([_ (random 6)])
             (define a (random (add1 n))) (define b (min n (+ a (random 60))))
             (case (random 6)
               [(0) (and (< a b) (hide-range a b))] [(1) (and (< a b) (replace-range a b "[...]"))] [(2) (virtual-text a "a hint")]
               [(3) (and (< a b) (style-range a b (list-ref '(heading link) (random 2))))]
               [(4) (virtual-text a (inline-view (inputs button-type #:key (random 3) (inputs text-type "ok"))))]
               [else (line-decoration a #:prefix "> " #:wrap-prefix 12 #:space-before (random 3) #:gutter (list (gutter-mark 'numbers "1")))])))))

(define (check-heights h say)
  (define f (flow-heights-flow h))
  (define fresh (whole f))
  (define by-start (for/hasheqv ([p (parts fresh)]) (values (car p) (told (cdr p)))))
  (check-equal? (index-invariant-errors (flow-heights-index h)) '() (say "sound"))
  ;; what it still holds to be known is so
  (for ([p (parts h)] #:when (and (measured? (cdr p)) (= (measured-age (cdr p)) (flow-heights-age h))))
    (check-equal? (told (cdr p)) (hash-ref by-start (car p) #f) (say (format "the block at ~a" (car p)))))
  (define all (rows f))
  (check-equal? (for/sum ([p (parts fresh)]) (measured-rows (cdr p))) (length all) (say "every row in one block"))
  (check-equal? (heights-total fresh) (for/sum ([r all]) (inexact->exact (flow-row-height r))) (say "as high as its rows")))

(test-case "after any edits what is known is what laying out afresh gives, and the rest is found"
  (random-seed 20)
  (for ([run 60])
    (define d0 (doc (string-append* (for/list ([_ 6]) (some-text)))))
    (define-values (_d _h)
      (for/fold ([d d0] [h (let ([h (make-flow-heights (flow-of d0 '()))]) (when (even? run) (heights-measure! h (lambda () #f))) h)] #:result (values d h)) ([step 14])
        (define-values (d* c) (random-edit d))
        (define n (rope-length (rich-text-rope d*)))
        (define kept (car (append (filter decoration-set? (drop (text-flow-sources (flow-heights-flow h)) 2)) (list empty-decoration-set))))
        (define set (if (zero? (random 3))
                        (random-decorations n)
                        (decoration-set-map kept (or c (changes-between (text-flow-text (flow-heights-flow h)) (rich-text-rope d*))))))
        (define f (flow-of d* (list set) #:width (if (zero? (random 15)) 120 200) #:view-size (lambda (v) (if (= 0 step) (values 40 30) (values 40 (+ 30 (* 20 (quotient step 5))))))))
        (define h* (if c (flow-heights-next h f c) (flow-heights-next h f)))
        (define (say what) (format "run ~a, step ~a: ~a, ~s\n~s\nbefore ~s" run step what (rope->string (rich-text-rope d*)) (decoration-set->list set) (decoration-set->list kept)))
        (check-heights h* say)
        (case (random 3)
          [(0) (void)]
          [(1) (heights-total h*)]
          [else (define n (random 5)) (define left n) (heights-measure! h* (lambda () (set! left (sub1 left)) (< left 0)))])
        (when (= 0 (random 4)) (heights-note! h* (list-ref (rows f) (random (length (rows f))))))
        (check-heights h* say)
        (values d* h*)))
    (heights-measure! _h (lambda () #f))
    (check-true (heights-known? _h))
    (check-equal? (map told (map cdr (parts _h))) (map told (map cdr (parts (whole (flow-heights-flow _h))))))))

;; ---- what an edit costs, and asking -------------------------------------------------------------------

(define paragraphs 400)
(define (paragraph i) (string-join (for/list ([j (+ 5 (modulo (* i 7) 40))]) (vector-ref words (modulo (+ i j) 7))) " "))
(define long (doc (string-join (for/list ([i paragraphs]) (paragraph i)) "\n")))
(define (unknown h) (sums-gap-chars (index-sums (flow-heights-index h))))
(define (typed d at s) (define c (changes-single (rope-length (rich-text-rope d)) at at s)) (rich-text (changes-apply c (rich-text-rope d)) (property-set-map (rich-text-properties d) c)))

(test-case "a key leaves all but its paragraph and the ones beside it known, in a table its row"
  (define h (whole (flow-of long '())))
  (check-true (heights-known? h))
  (define next (flow-heights-next h (flow-of (typed long 30000 "x") '())))
  (check-true (< 0 (unknown next) 1000) (format "~a characters" (unknown next)))
  (check-equal? (heights-total next) (heights-total (whole (flow-heights-flow next))))
  (check-true (heights-known? next) "and that is found when a height is asked for")
  (define-values (change _sel) (insert-table long 0 (table-text (for/list ([i 100]) (list (format "row ~a" i) "b")))))
  (define-values (with-table _back) (change-apply change long))
  (define at (text-table-cell-to (text-table-cell-ref (text-table-at with-table 0) 50 0)))
  (define of-table (whole (flow-of with-table '())))
  (define after (flow-heights-next of-table (flow-of (typed with-table at "x") '())))
  (check-true (< 0 (unknown after) 60) (format "~a characters" (unknown after))))

(test-case "where a row is and which row is there agree, known or guessed"
  (for ([known? '(#t #f)])
    (define f (flow-of long '()))
    (define h (if known? (whole f) (make-flow-heights f)))
    (define all (rows f))
    (when known?
      (for/fold ([y 0]) ([r all] [i (in-naturals)])
        (when (= 0 (modulo i 13))
          (check-equal? (heights-row-top h r) y)
          (define-values (q off) (heights-row-at h (+ y 5)))
          (check-equal? (flow-row-start q) (flow-row-start r))
          (check-= off 5 0))
        (+ y (inexact->exact (flow-row-height r)))))
    (define-values (first-row first-off) (heights-row-at h 0))
    (check-equal? (flow-row-start first-row) 0)
    (check-= first-off 0 0)
    (define-values (last-row _off) (heights-row-at h (heights-total h)))
    (check-equal? (flow-row-end last-row) (rope-length (text-flow-text f))))
  (define guess (heights-total (make-flow-heights (flow-of long '()))))
  (check-true (< 1/2 (/ guess (heights-total (whole (flow-of long '())))) 2) "the guess is near"))

(test-case "what changes no height leaves all known, and what may change any leaves guesses"
  (define (red d) (list (style-range 100 200 (text-style #:color "red" #:background 'accent))))
  (define (next-of before after #:width [width 200]) (flow-heights-next (whole (flow-of long before)) (flow-of long after #:width width)))
  (define mine (lambda (t from to) '()))
  (check-true (heights-known? (next-of '() (list (decoration-set (red long))))) "a colour")
  (check-true (heights-known? (next-of '() (list (line-number-source)))) "line numbers")
  (check-true (heights-known? (next-of (list (search-source (text-search "a"))) (list (search-source (text-search "b"))))) "what a search marks")
  (check-true (heights-known? (next-of (list mine) (list mine))) "a program's source that is still the same")
  (check-false (heights-known? (next-of (list mine) (list (lambda (t from to) '())))) "and another one")
  (check-false (heights-known? (next-of '() '() #:width 300)) "another width")
  ;; a source that says something else of a line far from the edit is found out where it shows
  (define tall? #f)
  (define changing (lambda (t from to) (if tall? (list (line-decoration (rope-line->offset t (rope-offset->line t from)) #:space-before 50)) '())))
  (define h (whole (flow-of long (list changing))))
  (set! tall? #t)
  (define next (flow-heights-next h (flow-of (typed long 30000 "x") (list changing))))
  (define before (heights-total next))
  (heights-note! next (flow-row-at (flow-heights-flow next) 0))
  (check-equal? (heights-total next) (+ before 50)))
