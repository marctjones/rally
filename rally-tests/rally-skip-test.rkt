#lang racket/base
;; Skipping unchanged subtrees (docs/DESIGN.md §6; rally #146): an element given the inputs it had is
;; not touched, nor is anything under it, and one given others changes only in what differs.
(require rackunit racket/list
         "../rally/private/tree/element-author.rkt" (only-in "../rally/private/tree/element.rkt" fresh-element-id element-host set-element-host! struct:tree-host tree-host tree-host-invalidated) "../rally/private/base/geom.rkt" "../rally/private/tree/signal.rkt"
         "../rally/private/tree/action.rkt" "../rally/private/tree/invoker.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/runtime/root.rkt" "../rally/private/elements/text.rkt" "../rally/private/elements/image.rkt"
         "../rally/private/elements/text-field.rkt" "../rally/private/elements/button.rkt" "../rally/private/elements/signal-view.rkt" "../rally/private/theme/default.rkt" "../rally/private/host/headless.rkt")

;; An element that counts its layouts.
(define layouts 0)
(define-element probe
  #:properties (properties [n 0 measure #:contract real?])
  #:content 'n
  #:layout (lambda (el c) (set! layouts (add1 layouts)) (constraints-clamp c (size 10 10))))

;; What thunk and the frame after it do in hl's tree: the elements made, the types of the elements
;; marked as changed (every property set marks one), and the probes laid out.
(define (work hl thunk)
  (define top (root-element (headless-root hl)))
  (define host (element-host top))
  (define marked '())
  (define id (fresh-element-id))
  (set! layouts 0)
  (set-element-host! top (struct-copy tree-host host
                                      [invalidated (lambda (el kinds)
                                                     (set! marked (cons (element-type-name (element-type el)) marked))
                                                     ((tree-host-invalidated host) el kinds))]))
  (parameterize ([current-invoker direct-invoker]) (thunk))
  (define made (- (fresh-element-id) id 1))
  (define changed (sort (remove-duplicates marked) symbol<?))
  (headless-frame! hl)
  (set-element-host! top host)
  (list made changed layouts))
(define nothing '(0 () 0))

(define (item-row item)
  (inputs stack-type #:orientation 'horizontal (inputs probe-type (cdr item)) (inputs text-type (car item))))

(test-case "same-inputs?: arguments, keys and children by equal?; signals and procedures by identity"
  (define s (signal "a"))
  (define (save run) (action 'save "Save" #:run run))
  (check-true (same-inputs? (inputs text-type "a") (inputs text-type "a")))
  (check-true (same-inputs? (item-row '("a" . 1)) (item-row (cons (string #\a) 1))))
  (check-false (same-inputs? (inputs text-type "a") (inputs text-type "b")))
  (check-false (same-inputs? (inputs text-type "a") (inputs text-type "a" #:name "A")))
  (check-false (same-inputs? (inputs text-type #:key 1) (inputs text-type #:key 2)))
  (check-true (same-inputs? (inputs-with-key (inputs text-type "a") 1) (inputs text-type #:key 1 "a")) "a key of its own can be given later (#566)")
  (check-false (same-inputs? (item-row '("a" . 1)) (item-row '("a" . 2))))
  (check-false (same-inputs? (inputs stack-type (inputs text-type "a")) (inputs stack-type)))
  (check-true (same-inputs? (inputs text-type s) (inputs text-type s)))
  (check-false (same-inputs? (inputs text-type s) (inputs text-type (signal "a"))))
  (check-true (same-inputs? (inputs button-type #:action (save void)) (inputs button-type #:action (save void))))
  (check-false (same-inputs? (inputs button-type #:action (lambda () s)) (inputs button-type #:action (lambda () s)))))

(test-case "a property the table marks incomparable always counts as changed"
  (define (paint g w h look) (void))
  (check-false (same-inputs? (inputs canvas-type paint) (inputs canvas-type paint)))
  (check-false (same-inputs? (inputs text-type "a" #:backdrop paint) (inputs text-type "a" #:backdrop paint)))
  (define c (inputs->element (inputs canvas-type paint)))
  (define hl (make-headless (column c) #:theme light-theme))
  (check-equal? (work hl (lambda () (update-element! c (inputs canvas-type paint)))) '(0 (canvas) 0)))

(test-case "inputs take what the constructor takes, and are checked as its arguments are"
  (check-exn #rx"text: contract violation.*text-content/c for #:text" (lambda () (inputs text-type 3)))
  (check-exn #rx"no property colour" (lambda () (inputs text-type "a" #:colour 1)))
  (check-exn #rx"two children have one key" (lambda () (inputs stack-type (inputs text-type #:key 1) (inputs text-type #:key 1))))
  (define el (inputs->element (inputs stack-type #:gap 4 #:key 'k (inputs text-type "a") #f (text "b"))))
  (check-true (column? el))
  (check-equal? (element-key el) 'k)
  (check-equal? (property el 'gap) 4)
  (check-equal? (for/list ([c (element-children el)]) (property c 'text)) '("a" "b"))
  (check-false (element-inputs (text "b")) "a constructor keeps none"))

(test-case "updating with equal inputs touches nothing; with others, only what differs"
  (define el (inputs->element (inputs stack-type (item-row '("a" . 1)) (item-row '("b" . 2)))))
  (define hl (make-headless (column el) #:theme light-theme))
  (define kids (element-descendants el))
  (check-equal? (work hl (lambda () (check-eq? (update-element! el (inputs stack-type (item-row '("a" . 1)) (item-row '("b" . 2)))) el)))
                nothing)
  (check-equal? (work hl (lambda () (update-element! el (inputs stack-type (item-row '("a" . 1)) (item-row '("c" . 2))))))
                '(0 (text) 0))
  (check-equal? (work hl (lambda () (update-element! el (inputs stack-type (item-row '("a" . 1)) (item-row '("c" . 3))))))
                '(0 (probe) 1))
  (check-true (andmap eq? (element-descendants el) kids) "every element stayed")
  (check-equal? (property (last kids) 'text) "c"))

(test-case "an argument no longer given goes back to its style or default; a signal is followed while it is given"
  (define s (signal "one")) (define s2 (signal "two"))
  (define el (inputs->element (inputs text-type s #:name "N")))
  (define hl (make-headless (column el) #:theme light-theme))
  (check-equal? (signal-observer-count s) 1)
  (check-eq? (update-element! el (inputs text-type s2)) el)
  (check-false (property el 'name))
  (check-equal? (property el 'text) "two")
  (signal-set! s "old") (signal-set! s2 "new")
  (check-equal? (property el 'text) "new")
  (check-equal? (signal-observer-count s) 0 "the first signal is let go at once")
  (update-element! el (inputs text-type "plain"))
  (signal-set! s2 "late")
  (check-equal? (property el 'text) "plain"))

(test-case "children: matched by key, else by order; another type is another element"
  (define (view . ks) (apply inputs stack-type (for/list ([k ks]) (inputs text-field-type #:key k (symbol->string k)))))
  (define el (inputs->element (view 'a 'b 'c)))
  (define was (element-children el))
  (define hl (make-headless (column el) #:theme light-theme))
  (root-focus! (headless-root hl) (second was))
  (update-element! el (view 'c 'b 'd))
  (check-eq? (first (element-children el)) (third was))
  (check-eq? (second (element-children el)) (second was))
  (check-eq? (root-focused (headless-root hl)) (second was) "focus stays")
  (check-equal? (map element-key (element-children el)) '(c b d))
  (define plain (inputs->element (inputs stack-type (inputs text-type "a") (inputs text-type "b"))))
  (define a (car (element-children plain)))
  (update-element! plain (inputs stack-type (inputs text-type "z") (inputs text-field-type "b")))
  (check-eq? (car (element-children plain)) a)
  (check-equal? (property a 'text) "z")
  (check-true (text-field? (second (element-children plain))))
  (define fresh (update-element! plain (inputs text-type "other")))
  (check-true (text? fresh) "another type at the top is a new element, for the caller to place"))

(test-case "a keyed view given an equal list does nothing; a changed item updates its element"
  (define items (signal (list (cons "a" 1) (cons "b" 2) (cons "c" 3)) #:equal? eq?))
  (define makes 0)
  (define v (keyed-view items (lambda (it) (set! makes (add1 makes)) (item-row it)) #:key car))
  (define hl (make-headless (column v) #:theme light-theme))
  (define was (element-children v))
  (set! makes 0)
  (check-equal? (work hl (lambda () (signal-set! items (list (cons "a" 1) (cons "b" 2) (cons "c" 3))))) nothing)
  (check-equal? makes 0)
  (check-equal? (work hl (lambda () (signal-set! items (list (cons "a" 1) (cons "b" 9) (cons "c" 3))))) '(0 (probe) 1))
  (check-equal? makes 1)
  (check-true (andmap eq? (element-children v) was))
  (signal-set! items (list (cons "c" 3) (cons "a" 1)))
  (check-equal? (element-children v) (list (third was) (first was)))
  (check-equal? (map element-key (element-children v)) '("c" "a")))

(test-case "a keyed view whose make gives elements makes the one of a changed item again, and keeps the others"
  (define items (signal '((1 . "one") (2 . "two"))))
  (define v (keyed-view items (lambda (it) (text (cdr it))) #:key car))
  (define hl (make-headless (column v) #:theme light-theme))
  (define two (second (element-children v)))
  (signal-set! items '((1 . "uno") (2 . "two")))
  (check-equal? (map (lambda (e) (property e 'text)) (element-children v)) '("uno" "two"))
  (check-eq? (second (element-children v)) two))

(test-case "a signal view whose make gives inputs updates its child in place"
  (define s (signal '("a" . 1)))
  (define v (signal-view s item-row))
  (define hl (make-headless (column v) #:theme light-theme))
  (define child (signal-view-child v))
  (define label (second (element-children child)))
  (signal-set! s '("b" . 1))
  (headless-frame! hl)
  (check-eq? (signal-view-child v) child)
  (check-equal? (property label 'text) "b")
  (define id (fresh-element-id))
  (signal-set! s '("c" . 1))
  (headless-frame! hl)
  (check-equal? (- (fresh-element-id) id) 1 "nothing was made")
  (define kept (signal-view s item-row #:keep? #t))
  (define hl2 (make-headless (column kept) #:theme light-theme))
  (define c1 (signal-view-child kept))
  (signal-set! s '("d" . 1))
  (check-not-eq? (signal-view-child kept) c1)
  (signal-set! s '("c" . 1))
  (check-eq? (signal-view-child kept) c1))
