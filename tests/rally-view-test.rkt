#lang racket/base
;; Rally's observable state, bound properties, keyed views and the semantic tree (design §7, §9).
(require rackunit racket/list
         "../obs.rkt" "../element.rkt" "../layout.rkt" "../root.rkt"
         "../view.rkt" "../a11y.rkt" "../geom.rkt"
         "../controls/simple.rkt" "../controls/text-input.rkt" "../theme/default.rkt"
         "../host/headless.rkt")

(test-case "observables: set, update, derive, equal values are no change"
  (define a (obs 1))
  (define seen '())
  (define stop (obs-observe! a (lambda (v) (set! seen (cons v seen)))))
  (:= a 2) (<~ a add1) (:= a 3)
  (check-equal? seen '(3 2))
  (define d (~> a (lambda (v) (* 10 v))))
  (:= a 4)
  (check-equal? (obs-peek d) 40)
  (stop) (:= a 5)
  (check-equal? seen '(4 3 2)))

(test-case "transactions: observers run once, after, and never see a half-made update"
  (define lo (obs 0)) (define hi (obs 10))
  (define both (obs-combine list lo hi))
  (define seen '())
  (obs-observe! both (lambda (v) (set! seen (cons v seen))))
  (with-transaction (:= lo 20) (:= hi 30))
  (check-true (for/and ([v seen]) (<= (first v) (second v))) "lo never above hi... except mid-transaction")
  (check-equal? (car seen) '(20 30))
  (define runs 0)
  (define o (obs 0))
  (obs-observe! o (lambda (v) (set! runs (add1 runs))))
  (with-transaction (:= o 1) (:= o 2) (with-transaction (:= o 3)))
  (check-equal? runs 1)
  (check-equal? (obs-peek o) 3))

(test-case "one-way binding: a bound control shows its observable and reports changes; it never writes back"
  (define title (obs "Save"))
  (define wrap (obs #f))
  (define text (obs "draft"))
  (define reported '())
  (define b (button title))
  (define c (checkbox "Wrap" #:checked? wrap #:on-change (lambda (on?) (set! reported (cons on? reported)))))
  (define f (text-input text #:on-change (lambda (s) (:= text s))))
  (define hl (make-headless (stack #:align 'start b c f) #:theme light-theme))
  (:= title "Save all")
  (headless-frame! hl)
  (check-equal? (second (semantic-tree b)) "Save all" "the button's label follows the observable")
  (check-true (> (rect-w (element-bounds b)) 0))
  (define cb (element-absolute-bounds c))
  (headless-click! hl (+ (rect-x cb) 8) (+ (rect-y cb) 8))
  (check-equal? reported '(#t) "the change is reported")
  (check-false (obs-peek wrap) "and not written back")
  (check-false (prop-ref c 'checked?) "so the bound checkbox still shows the observable")
  (:= wrap #t)
  (check-true (prop-ref c 'checked?) "once the caller stores it, it shows")
  (headless-key! hl 'tab)                       ; the click focused the checkbox; the field is next
  (check-eq? (root-focused (headless-root hl)) f)
  (headless-key! hl 'end) (headless-key! hl #\!)
  (check-equal? (obs-peek text) "draft!" "the field's callback stored it")
  (check-equal? (text-input-value f) "draft!")
  (:= text "fresh")
  (check-equal? (text-input-value f) "fresh"))

(test-case "an unbound control keeps its own state"
  (define c (checkbox "Wrap"))
  (define hl (make-headless (stack #:align 'start c) #:theme light-theme))
  (headless-frame! hl)
  (define cb (element-absolute-bounds c))
  (headless-click! hl (+ (rect-x cb) 8) (+ (rect-y cb) 8))
  (check-true (prop-ref c 'checked?)))

(test-case "derived observables are read-only, and follow their sources through a chain"
  (define n (obs 1))
  (define doubled (~> n (lambda (v) (* 2 v))))
  (define label-text (~> doubled number->string))
  (check-exn #rx"read-only" (lambda () (:= doubled 5)))
  (collect-garbage) (collect-garbage)
  (:= n 4)
  (check-equal? (obs-peek label-text) "8" "the middle of the chain was kept alive by its end")
  (check-true (obs-derived? label-text))
  (check-false (obs-derived? n)))

(test-case "a dropped element's observer goes away"
  (define o (obs "a"))
  (let ([l (label o)]) (void l))
  (collect-garbage) (collect-garbage)
  (:= o "b") (:= o "c")
  (check-equal? (obs-observer-count o) 0))

(test-case "keyed views keep an element (and its state) while its item stays"
  (define items (obs '((1 . "one") (2 . "two") (3 . "three"))))
  (define made 0)
  (define lst (view-list items #:key car #:gap 2
                         #:make (lambda (it) (set! made (add1 made)) (text-input (cdr it)))))
  (define hl (make-headless lst #:theme light-theme))
  (check-equal? made 3)
  (define two (second (element-children lst)))
  (headless-key! hl 'tab) (headless-key! hl 'tab)
  (check-eq? (root-focused (headless-root hl)) two)
  (:= items '((3 . "three") (2 . "two") (4 . "four")))
  (headless-frame! hl)
  (check-equal? made 4 "only the new item is built")
  (check-eq? (second (element-children lst)) two)
  (check-eq? (root-focused (headless-root hl)) two "focus stays with the kept element")
  (check-equal? (map element-key (element-children lst)) '(3 2 4))
  (check-exn #rx"unique" (lambda () (:= items '((1 . "a") (1 . "b"))))))

(test-case "the semantic tree: roles, names, values, states; plain containers flattened"
  (define tree (stack (label "Settings")
                      (stack #:orientation 'horizontal (checkbox "Wrap lines" #:checked? #t)
                             (button "Off" #:enabled? #f))
                      (text-input "Ada" #:name "Name")))
  (define hl (make-headless tree #:theme light-theme))
  (headless-key! hl 'tab)
  (check-equal? (semantic-tree tree)
                '(group #f #f ()
                        ((label "Settings" #f () ())
                         (checkbox "Wrap lines" #f (checked focused) ())
                         (button "Off" #f (disabled) ())
                         (text-input "Name" "Ada" () ()))))
  (check-equal? (length (remove-duplicates (semantic-node-ids tree))) 5 "node ids are the elements' ids"))
