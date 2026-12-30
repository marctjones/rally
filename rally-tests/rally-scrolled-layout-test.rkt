#lang racket/base
;; What a change in a scrolled list costs, and that the layout it leaves is the one that everything laid out anew would have (rally #686)
(void (putenv "RALLY_HOST" "headless"))
(require rackunit racket/list
         "../rally/private/base/geom.rkt" (only-in "../rally/private/drawing/picture.rkt" picture-pixels) "../rally/private/tree/element.rkt" "../rally/private/tree/signal.rkt" "../rally/private/mechanisms/layout.rkt"
         "../rally/private/elements/text.rkt" "../rally/private/elements/scroll-area.rkt" (only-in "../rally/private/paint-kit/scroll-bar.rkt" scroll-thumb) "../rally/private/elements/signal-view.rkt"
         "../rally/private/theme/default.rkt" "../rally/private/host/headless.rkt" "../rally/private/language/live.rkt")

(define (shown el [w 200] [h 100]) (make-headless el #:width w #:height h #:theme light-theme))
(define (layouts-of thunk) (define before (layouts-run)) (thunk) (- (layouts-run) before))
(define (area-of rows) (sum-area rows))
(define (sum-area rs) (for/sum ([r (in-list rs)]) (* (rect-w r) (rect-h r))))
(define (item n text) (cons n text))
(define (rows n) (for/list ([i n]) (item i "one")))
(define (put xs i text) (append (take xs i) (list (item i text)) (drop xs (add1 i))))

(test-case "one row that changes among a thousand is laid out, with what it is in, and no other; and it alone is painted again"
  (for ([view (list (lambda (s) (keyed-view s #:key car (lambda (x) (inputs text-type (cdr x)))))
                    (lambda (s) (each-child s car (lambda (x) (text (signal-map cdr x))) '() '())))])
    (define s (signal (rows 1000)))
    (define list-of (view s))
    (define hl (shown (scroll-area list-of)))
    (headless-frame! hl)
    (define kept (element-children list-of))
    (for ([i '(1 2 1 700)] [new '("two" "three" "four" "five")])      ; again and again: no row is left that costs more
      (define damage '())
      (define laid (layouts-of (lambda () (signal-set! s (put (signal-peek s) i new)) (set! damage (headless-frame! hl)))))
      (check-true (< laid 12) (format "~a layouts" laid))
      (check-true (<= (area-of damage) (* 200 30)) (format "~a" damage))
      (check-equal? (property (list-ref (element-children list-of) i) 'text) new))
    (check-true (andmap eq? kept (element-children list-of)))))

(test-case "a bar comes and goes as the content needs it, at the edge too"
  ;; in the full width the text is on fewer lines than beside a bar
  (define long "several words that go on in a second line and then a third one, or so")
  (define t (text long #:wrap? #t))
  (define filler (text "x"))
  (define area (scroll-area (column t filler)))
  (define hl (shown area 200 300))
  (define (bar?) (< (size-w (element-size (car (element-children area)))) 200))
  (define (fresh-bar? words h)
    (define other (scroll-area (column (text words #:wrap? #t) (text "x"))))
    (headless-frame! (shown other 200 h))
    (< (size-w (element-size (car (element-children other)))) 200))
  (define seen
    (for*/list ([h (in-list '(300 20 60 58 56 54 52 50 48 46 44 42 40 38 36 34 300 38 40 42 44 300 20 46))] [words (in-list (list long "short" long))])
      (headless-resize! hl 200 h)
      (set-property! t 'text words)
      (headless-frame! hl)
      (check-equal? (bar?) (fresh-bar? words h) (format "~a high, ~s" h words))
      (bar?)))
  (check-equal? (length (remove-duplicates seen)) 2))

;; ---- anything, against the same laid out anew -------------------------------------------------------

(define words '#("a" "some" "longer words" "a line that is wider than most of what it is in" "two\nlines"))
(define (random-text) (vector-ref words (random (vector-length words))))
;; A description: (vector kind options children), which is changed in place together with the element made of it
(define (random-node depth)
  (define kind (if (zero? depth) 'text (vector-ref '#(text text column column row wrap grid scroll) (random 8))))
  (vector kind
          (case kind
            [(text) (list (random-text) (zero? (random 2)) (random 2))]
            [else (list (random 5) (random 2) (random 4))])
          (if (eq? kind 'text) '() (for/list ([_ (add1 (random 4))]) (random-node (sub1 depth))))))
(define (build! node made)
  (define-values (kind o) (values (vector-ref node 0) (vector-ref node 1)))
  (define kids (for/list ([k (in-list (vector-ref node 2))]) (build! k made)))
  (define el
    (case kind
      [(text) (text (car o) #:wrap? (cadr o) #:grow (caddr o))]
      [(column) (column #:gap (car o) #:grow (cadr o) #:align (list-ref '(stretch start center end) (caddr o)) kids)]
      [(row) (row #:gap (car o) #:align (list-ref '(stretch start center end) (caddr o)) kids)]
      [(wrap) (wrap-row #:gap (car o) kids)]
      [(grid) (for ([k (in-list kids)] [i (in-naturals)]) (set-property! k 'grid-row (quotient i 2)) (set-property! k 'grid-column (remainder i 2)))
              (grid #:columns (list auto (fr 1)) #:rows (list auto auto) kids)]
      [(scroll) (scroll-area (column kids) #:width 120 #:height (+ 20 (* 10 (car o))))]))
  (hash-set! made node el)
  el)
(define (pixels hl) (call-with-values (lambda () (picture-pixels (headless-picture hl))) list))
(define (places el) (cons (element-bounds el) (map places (element-children el))))
(define (nodes-in node) (cons node (append-map nodes-in (vector-ref node 2))))

(test-case "after any changes everything stands where it would if it were all laid out anew"
  (for ([seed (in-range 150)])
    (random-seed seed)
    (define top (vector 'column (list 2 0 0) (for/list ([_ 5]) (random-node 3))))
    (define made (make-hasheq))
    (define hl (shown (scroll-area (build! top made))))
    (headless-frame! hl)
    (define all (list->vector (nodes-in top)))
    (define-values (w h) (values 200 100))
    (for ([step 8])
      (for ([_ (add1 (random 2))])
        (define node (vector-ref all (random (vector-length all))))
        (define el (hash-ref made node))
        (define o (vector-ref node 1))
        (case (vector-ref node 0)
          [(text) (define new (random-text)) (vector-set! node 1 (cons new (cdr o))) (set-property! el 'text new)]
          [(column row wrap) (define new (random 9)) (vector-set! node 1 (cons new (cdr o))) (set-property! el 'gap new)]
          [else (void)]))
      (when (zero? (random 3)) (set! w (+ 60 (random 300))) (set! h (+ 30 (random 700))) (headless-resize! hl w h))
      (headless-frame! hl)
      (define anew (scroll-area (build! top (make-hasheq))))
      (define hl-anew (shown anew w h))
      (headless-frame! hl-anew)
      ;; and shows it: what was painted again was enough
      (when (= step 7) (check-true (equal? (pixels hl) (pixels hl-anew)) (format "seed ~a: pixels" seed)))
      (check-equal? (places (element-root (hash-ref made top))) (places anew) (format "seed ~a, step ~a" seed step)))))

;; Many cells of a table change at once, each damaging its own place, which are joined to a few (rally #704).
(test-case "a table with some, many or all of its cells changed shows what the same table made anew shows"
  (define all (lambda (r c) #t))
  (for* ([gap '(0 2)]
         [which (list all (lambda (r c) (= r 3)) (lambda (r c) (memv c '(0 5))) (lambda (r c) (zero? (modulo (+ r (* 3 c)) 7))))])
    (define words (for*/hash ([r 40] [c 6]) (values (cons r c) (signal "one"))))
    (define (table word)
      (scroll-area (apply column #:gap gap (for/list ([r 40]) (apply row #:gap 6 (for/list ([c 6]) (text (word r c) #:width 40)))))))
    (define hl (shown (table (lambda (r c) (hash-ref words (cons r c)))) 320 200))
    (headless-frame! hl)
    (for ([(at s) (in-hash words)] #:when (which (car at) (cdr at))) (signal-set! s "seven"))
    (headless-frame! hl)
    (define hl-anew (shown (table (lambda (r c) (if (which r c) "seven" "one"))) 320 200))
    (headless-frame! hl-anew)
    (check-true (andmap equal? (pixels hl) (pixels hl-anew)))))

;; ---- each ---------------------------------------------------------------------------------------------

(test-case "each row shows its item, whatever came, went or changed place, and sees no half of a change"
  (random-seed 7)
  (define all (signal (rows 6)))
  (define word (signal "one"))
  (define mixed '())
  (define v (each-child all car
                        (lambda (x) (text (computed (lambda ()
                                                      (define text (cdr (signal-ref x)))
                                                      (unless (or (equal? text (signal-ref word)) (not (assv (car (signal-ref x)) (signal-peek all))))   ; one that is gone is what it was
                                                        (set! mixed (cons text mixed)))
                                                      (format "~a ~a" (car (signal-ref x)) text)))))
                        '() '()))
  (define hl (shown v))
  (for ([i 200])
    (define now (signal-peek all))
    (define new (number->string i))
    (define next
      (case (random 5)
        [(0) (cons (item (+ 100 i) new) now)]
        [(1) (if (pair? now) (remove (list-ref now (random (length now))) now) now)]
        [(2) (shuffle now)]
        [(3) (append now (list (item (+ 1000 i) new)))]
        [else now]))
    (with-transaction (signal-set! all (for/list ([x (in-list next)]) (item (car x) new))) (signal-set! word new))
    (headless-frame! hl)
    (check-equal? (for/list ([el (in-list (element-children v))]) (property el 'text))
                  (for/list ([x (in-list (signal-peek all))]) (format "~a ~a" (car x) new))))
  (check-equal? mixed '()))

(test-case "a keyed view of a list with a key twice is refused, and goes right with the next list"
  (define s (signal (rows 3)))
  (define v (each-child s car (lambda (x) (text (signal-map cdr x))) '() '()))
  (define hl (shown v))
  (define (texts) (for/list ([el (in-list (element-children v))]) (property el 'text)))
  (signal-set! s (list (item 0 "a") (item 0 "b") (item 2 "c")))
  (headless-frame! hl)
  (signal-set! s (list (item 0 "d") (item 1 "e") (item 2 "f")))
  (headless-frame! hl)
  (check-equal? (texts) '("d" "e" "f")))

(test-case "the thumb of a very low view stays inside it, and can still be moved"
  (for ([track '(8 20 24 26 200)])
    (define thumb (scroll-thumb track track 1000 1))
    (check-true (< (cdr thumb) track))
    (check-= (+ (car thumb) (cdr thumb)) track 1e-9)))
