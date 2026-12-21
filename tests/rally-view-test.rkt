#lang racket/base
;; Rally's observable state, bound properties, keyed views and the semantic tree (design §7, §9).
(require rackunit racket/list
         "../rally/obs.rkt" "../rally/element.rkt" "../rally/layout.rkt" "../rally/root.rkt"
         "../rally/view.rkt" "../rally/a11y.rkt" "../rally/geom.rkt"
         "../rally/controls/simple.rkt" "../rally/controls/text-input.rkt" "../rally/theme/default.rkt"
         "../rally/host/headless.rkt")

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

(test-case "a property given an observable follows it, and a control writes back to it"
  (define title (obs "Save"))
  (define wrap (obs #f))
  (define text (obs "draft"))
  (define b (button title))
  (define c (checkbox "Wrap" #:checked? wrap))
  (define f (text-input text))
  (define hl (make-headless (stack #:align 'start b c f) #:theme light-theme))
  (:= title "Save all")
  (headless-frame! hl)
  (check-equal? (prop-ref b 'text) "Save all")
  (check-true (> (rect-w (element-bounds b)) 0))
  (define cb (element-absolute-bounds c))
  (headless-click! hl (+ (rect-x cb) 8) (+ (rect-y cb) 8))
  (check-equal? (obs-peek wrap) #t "the checkbox wrote its state back")
  (:= wrap #f)
  (check-false (prop-ref c 'checked?))
  (headless-key! hl 'tab)                       ; the click focused the checkbox; the field is next
  (check-eq? (root-focused (headless-root hl)) f)
  (headless-key! hl 'end) (headless-key! hl #\!)
  (check-equal? (obs-peek text) "draft!")
  (:= text "fresh")
  (check-equal? (text-input-value f) "fresh"))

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
