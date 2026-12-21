#lang racket/base
;; Rally's signal state, bound properties, keyed views and the accessibility tree (design §7, §9).
(require rackunit racket/list
         "../signal.rkt" "../element.rkt" "../layout.rkt" "../root.rkt"
         "../view.rkt" "../accessibility.rkt" "../geom.rkt"
         "../controls/simple.rkt" "../elements/text-field.rkt" "../elements/signal-view.rkt" "../theme/default.rkt"
         "../host/headless.rkt")

(test-case "signals: set, update, derive, equal values are no change"
  (define a (signal 1))
  (define seen '())
  (define stop (signal-observe! a (lambda (v) (set! seen (cons v seen)))))
  (signal-set! a 2) (signal-update! a add1) (signal-set! a 3)
  (check-equal? seen '(3 2))
  (define d (signal-map (lambda (v) (* 10 v)) a))
  (signal-set! a 4)
  (check-equal? (signal-ref d) 40)
  (stop) (signal-set! a 5)
  (check-equal? seen '(4 3 2)))

(test-case "transactions: observers run once, after, and never see a half-made update"
  (define lo (signal 0)) (define hi (signal 10))
  (define both (signal-map list lo hi))
  (define seen '())
  (signal-observe! both (lambda (v) (set! seen (cons v seen))))
  (with-transaction (signal-set! lo 20) (signal-set! hi 30))
  (check-true (for/and ([v seen]) (<= (first v) (second v))) "lo never above hi... except mid-transaction")
  (check-equal? (car seen) '(20 30))
  (define runs 0)
  (define o (signal 0))
  (signal-observe! o (lambda (v) (set! runs (add1 runs))))
  (with-transaction (signal-set! o 1) (signal-set! o 2) (with-transaction (signal-set! o 3)))
  (check-equal? runs 1)
  (check-equal? (signal-ref o) 3))

(test-case "one-way binding: a bound control shows its signal and reports changes; it never writes back"
  (define title (signal "Save"))
  (define wrap (signal #f))
  (define text (signal "draft"))
  (define reported '())
  (define b (button title))
  (define c (checkbox "Wrap" #:checked? wrap #:on-change (lambda (on?) (set! reported (cons on? reported)))))
  (define f (text-field text #:on-change (lambda (s) (signal-set! text s))))
  (define hl (make-headless (column #:align 'start b c f) #:theme light-theme))
  (signal-set! title "Save all")
  (headless-frame! hl)
  (check-equal? (second (accessibility-tree b)) "Save all" "the button's label follows the signal")
  (check-true (> (rect-w (element-bounds b)) 0))
  (define cb (element-absolute-bounds c))
  (headless-click! hl (+ (rect-x cb) 8) (+ (rect-y cb) 8))
  (check-equal? reported '(#t) "the change is reported")
  (check-false (signal-ref wrap) "and not written back")
  (check-false (property c 'checked?) "so the bound checkbox still shows the signal")
  (signal-set! wrap #t)
  (check-true (property c 'checked?) "once the caller stores it, it shows")
  (headless-key! hl 'tab)                       ; the click focused the checkbox; the field is next
  (check-eq? (root-focused (headless-root hl)) f)
  (headless-key! hl 'end) (headless-key! hl #\!)
  (check-equal? (signal-ref text) "draft!" "the field's callback stored it")
  (check-equal? (text-field-value f) "draft!")
  (signal-set! text "fresh")
  (check-equal? (text-field-value f) "fresh"))

(test-case "an unbound control keeps its own state"
  (define c (checkbox "Wrap"))
  (define hl (make-headless (column #:align 'start c) #:theme light-theme))
  (headless-frame! hl)
  (define cb (element-absolute-bounds c))
  (headless-click! hl (+ (rect-x cb) 8) (+ (rect-y cb) 8))
  (check-true (property c 'checked?)))

(test-case "derived signals are read-only, and follow their sources through a chain"
  (define n (signal 1))
  (define doubled (signal-map (lambda (v) (* 2 v)) n))
  (define label-text (signal-map number->string doubled))
  (check-exn #rx"writable-signal[?]" (lambda () (signal-set! doubled 5)) "only a writable signal can be set")
  (check-exn #rx"writable-signal[?]" (lambda () (signal-update! doubled add1)))
  (collect-garbage) (collect-garbage)
  (signal-set! n 4)
  (check-equal? (signal-ref label-text) "8" "the middle of the chain was kept alive by its end")
  (check-false (writable-signal? label-text))
  (check-true (writable-signal? n)))

(test-case "computed: reads what its thunk reads, each time, and follows only that"
  (define show-b? (signal #f)) (define a (signal 1)) (define b (signal 2))
  (define runs 0)
  (define c (computed (lambda () (set! runs (add1 runs)) (if (signal-ref show-b?) (signal-ref b) (signal-ref a)))))
  (check-equal? (signal-ref c) 1)
  (signal-set! b 20)
  (check-equal? runs 1 "b is not read yet, so its change does not run the thunk")
  (signal-set! show-b? #t)
  (check-equal? (signal-ref c) 20)
  (signal-set! a 10)
  (check-equal? (signal-ref c) 20)
  (check-equal? (signal-observer-count a) 0 "a is no longer read, so no longer observed")
  (check-true (signal? c))
  (check-false (writable-signal? c)))

(test-case "a dropped element's observer goes away"
  (define o (signal "a"))
  (let ([l (text o)]) (void l))
  (collect-garbage) (collect-garbage)
  (signal-set! o "b") (signal-set! o "c")
  (check-equal? (signal-observer-count o) 0))

(test-case "keyed views keep an element (and its state) while its item stays"
  (define items (signal '((1 . "one") (2 . "two") (3 . "three"))))
  (define made 0)
  (define lst (signal-view items (lambda (it) (set! made (add1 made)) (text-field (cdr it))) #:key car #:gap 2))
  (define hl (make-headless lst #:theme light-theme))
  (check-equal? made 3)
  (define two (second (element-children lst)))
  (headless-key! hl 'tab) (headless-key! hl 'tab)
  (check-eq? (root-focused (headless-root hl)) two)
  (signal-set! items '((3 . "three") (2 . "two") (4 . "four")))
  (headless-frame! hl)
  (check-equal? made 4 "only the new item is built")
  (check-eq? (second (element-children lst)) two)
  (check-eq? (root-focused (headless-root hl)) two "focus stays with the kept element")
  (check-equal? (map element-key (element-children lst)) '(3 2 4))
  (check-exn #rx"unique" (lambda () (signal-set! items '((1 . "a") (1 . "b"))))))

(test-case "a keyed view with #:orientation 'horizontal is a row"
  (define items (signal '("a" "b")))
  (define lst (signal-view items (lambda (s) (button s)) #:key values #:orientation 'horizontal #:gap 4))
  (check-true (row? lst))
  (check-true (column? (signal-view items (lambda (s) (button s)) #:key values))))

(test-case "the accessibility tree: roles, names, values, states; plain containers flattened"
  (define tree (column (text "Settings")
                      (row (checkbox "Wrap lines" #:checked? #t)
                             (button "Off" #:enabled? #f))
                      (text-field "Ada" #:name "Name")))
  (define hl (make-headless tree #:theme light-theme))
  (headless-key! hl 'tab)
  (check-equal? (accessibility-tree tree)
                '(group #f #f ()
                        ((label "Settings" #f () ())
                         (checkbox "Wrap lines" #f (checked focused) ())
                         (button "Off" #f (disabled) ())
                         (text-input "Name" "Ada" () ()))))
  (check-equal? (length (remove-duplicates (accessibility-node-ids tree))) 5 "node ids are the elements' ids"))

(test-case "a child a signal-view makes while it is laid out is styled before it paints"
  ;; the signal-view makes its child during layout; the same frame paints it, so its style must be applied
  ;; by then (a text field drawn unstyled has no background colour and fails to paint)
  (define page (signal 'a))
  (define view (signal-view page (lambda (v) (column (text-field (symbol->string v)))) #:keep? #t))
  (define hl (make-headless (column view) #:theme light-theme))
  (signal-set! page 'b)
  (headless-key! hl 'tab)
  (define field (car (element-children (car (element-children view)))))
  (check-true (text-field? field))
  (check-equal? (text-field-value field) "b"))
