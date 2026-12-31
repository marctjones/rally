#lang racket/base
;; Constructors and their contracts (tree/constructor.rkt, rally #34): every element's and control's procedure carries a
;; contract that lists its keywords, each with its property's contract, and refuses what the contract refuses.
(require (only-in "../rally/private/controls/number-field.rkt" number-field) rackunit racket/contract/base racket/list racket/set
         "../rally/private/tree/element-author.rkt" "../rally/private/tree/property.rkt" "../rally/private/tree/signal.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/mechanisms/item-source.rkt" "../rally/private/description/describe.rkt" "../rally/private/mechanisms/dock-layout.rkt"
         (only-in "../rally/private/tree/constructor.rkt" property-keyword) "../rally/private/paint-kit/base.rkt"
         "../rally/private/elements/text.rkt" "../rally/private/elements/image.rkt" "../rally/private/elements/button.rkt" "../rally/private/elements/text-field.rkt" "../rally/private/elements/text-view.rkt"
         "../rally/private/elements/scroll-area.rkt" "../rally/private/elements/split-pane.rkt" "../rally/private/elements/split-view.rkt" "../rally/private/elements/popup.rkt" "../rally/private/elements/list-view.rkt"
         "../rally/private/elements/grid-view.rkt" "../rally/private/elements/signal-view.rkt" "../rally/private/elements/dock.rkt" "../rally/private/elements/menu-strip.rkt"
         "../rally/private/controls/simple.rkt" "../rally/private/controls/text-area.rkt" "../rally/private/controls/choice.rkt" "../rally/private/controls/icon-button.rkt" "../rally/private/controls/toolbar.rkt" "../rally/private/controls/tabs.rkt"
         "../rally/private/controls/tree.rkt" "../rally/private/controls/data-grid.rkt" "../rally/private/description/description-view.rkt" "../rally/private/controls/task-view.rkt" "../rally/private/description/place-view.rkt")

(define-element dial
  #:properties (properties [value 0.0 paint #:contract (real-in 0 1)] [on-change #f #:contract (or/c #f (takes/c (-> real? any)))]))

;; a constructor and a call of it, through whatever procedure stands for it
(define constructors
  (list (cons dial (lambda (f) (f #:value 0.5))) (cons row (lambda (f) (f (text "a") #f))) (cons column (lambda (f) (f #:gap 2 (text "a"))))
        (cons grid (lambda (f) (f #:columns (list 10 auto (fr 1)))))
        (cons text (lambda (f) (f "a"))) (cons image (lambda (f) (f 'folder #:size 12))) (cons canvas (lambda (f) (f void)))
        (cons button (lambda (f) (f "OK" #:action void))) (cons text-field (lambda (f) (f (signal "a") #:placeholder "b")))
        (cons text-area (lambda (f) (f "a" #:lines 2))) (cons text-view (lambda (f) (f (text-document "a")))) (cons scroll-area (lambda (f) (f (text "a"))))
        (cons split-pane (lambda (f) (f #:position 100 (text "a") (text "b")))) (cons split-view (lambda (f) (f (text "a") (text "b")))) (cons popup (lambda (f) (f #:open? #f (text "a"))))
        (cons list-view (lambda (f) (f #:source (list-source '(1 2))))) (cons grid-view (lambda (f) (f #:frozen-rows 1)))
        (cons signal-view (lambda (f) (f (signal "a") text #:keep? #t))) (cons keyed-view (lambda (f) (f (signal '("a")) text #:key values)))
        (cons dock (lambda (f) (f #:pane text))) (cons dock-tab (lambda (f) (f "a")))
        (cons checkbox (lambda (f) (f "a" #:checked? #t))) (cons choice (lambda (f) (f '("a" "b") #:selected "b")))
        (cons icon-button (lambda (f) (f 'folder #:name "Open"))) (cons toolbar (lambda (f) (f (button "a") 'separator)))
        (cons tabs (lambda (f) (f (list (tab 'a "a" (text "a"))) #:name "Pages"))) (cons tree (lambda (f) (f '(1) (lambda (v) '()))))
        (cons data-grid (lambda (f) (f #:cell-bar? #f #:grow 1))) (cons description-view (lambda (f) (f (text/data "a"))))
        (cons task-view (lambda (f) (f (signal 1) add1 #:pending (lambda () (text "")) #:done (lambda (v) (text "")) #:failed (lambda (e) (text "")))))))

(define (~a* v) (format "~a" v))
(define (keywords f) (define-values (required all) (procedure-keywords f)) (list required all))
(for ([c (in-list (cons (cons place-view #f) constructors))])
  (define make (car c))
  (test-case (format "~a carries a contract with its keywords, and works under it" (object-name make))
    (check-true (constructor? make))
    (check-equal? (list->set (second (keywords make))) (list->set (cons '#:key (map property-keyword (constructor-properties make)))))
    (define contract (value-contract make))
    (check-true (and (contract? contract) (not (procedure? contract))))
    (when (cdr c)
      (check-true (element? ((cdr c) make)))
      (define checked (invariant-assertion contract make))
      (check-equal? (keywords checked) (keywords make))
      (check-true (element? ((cdr c) checked))))))

(test-case "the contract names the types: a callback's arguments, a property's values, the element"
  (define said (format "~s" (contract-name (value-contract dial))))
  (check-regexp-match #rx"#:on-change [(]or/c signal[?] [(]or/c #f [(]-> real[?] any[)][)][)]" said)
  (check-regexp-match #rx"#:value [(]or/c signal[?] [(]real-in 0 1[)][)]" said)
  (check-regexp-match #rx"dial[?][)]$" said))

(test-case "a value the contract refuses is refused by the constructor itself, which names the keyword"
  (check-exn #rx"dial: contract violation.*[(]real-in 0 1[)] for #:value" (lambda () (dial #:value 2)))
  (check-exn #rx"dial: contract violation.*for #:value" (lambda () (dial #:value (signal 2))))
  (check-exn #rx"[(]-> real[?] any[)][)] for #:on-change" (lambda () (dial #:on-change (lambda () 1))))
  (check-exn #rx"tabs: contract violation.*for #:placement" (lambda () (tabs '() #:placement 'first)))
  (check-exn #rx"grid: contract violation.*for #:columns" (lambda () (grid #:columns '(wide))))
  (check-exn #rx"#:colour" (lambda () (keyword-apply dial '(#:colour) '("red") '())))
  (check-exn #rx"#:done" (lambda () (keyword-apply task-view '(#:failed #:pending) (list void void) (list (signal 1) add1)))))

(test-case "a list among the children is the children in it, to any depth, for every way to say children (#289)"
  (define a (text "a")) (define b (text "b")) (define c (text "c")) (define d (text "d"))
  (check-equal? (element-children (row a (list b #f (list c)) '() d)) (list a b c d))
  (check-equal? (length (element-children (grid (for/list ([s '("1" "2")]) (button s))))) 2 "a list alone")
  (check-equal? (button-text (button (list "Save" (list "all")))) "Save all" "a control's words too")
  (check-equal? (length (element-children (inputs->element (inputs stack-type (list (inputs text-type "a") (list (inputs text-type "b"))) #f)))) 2)
  (check-equal? (row/data (list (text/data "a") (list (text/data "b"))) #f) (row/data (text/data "a") (text/data "b")))
  (check-exn #rx"contract violation.*element[?]" (lambda () (row (list "a"))))
  (check-exn #rx"text: contract violation.*text-content/c" (lambda () (text '(1))) "a list in the place of a type's content"))

(test-case "a control's own properties give its build what the caller left out"
  (define seen #f)
  (define meter
    (control-procedure 'meter dial-type (properties [unit "kg" #:contract string?] [format-with ~a* #:contract (takes/c (-> real? string?))])
      (lambda (opts pass) (set! seen opts) (pass dial #:value 0.25))))
  (check-equal? (property (meter #:value 0.5) 'value) 0.5)
  (check-equal? (hash-ref seen '#:unit) "kg")
  (meter #:unit "g")
  (check-equal? (hash-ref seen '#:unit) "g")
  (check-equal? (map property-spec-name (constructor-own-properties meter)) '(format-with unit))
  (check-equal? (map property-spec-default-source (constructor-own-properties meter)) '(~a* "kg")))

(test-case "a computed signal that makes an element doesn't depend on what the element follows by itself (#683)"
  (define-syntax-rule (check-made-once s v e)
    (let* ([runs 0] [c (computed (lambda () (set! runs (add1 runs)) e))])
      (signal-peek c) (signal-set! s v) (signal-peek c)
      (check-equal? runs 1 (format "~s" 'e))))
  (let ([s (signal "a")])
    (check-made-once s "b" (text s)) (check-made-once s "a" (button s #:action void)) (check-made-once s "b" (text-field s #:name "x"))
    (check-made-once s "a" (text-area s #:name "x")))
  (let ([s (signal "a")]) (check-made-once s "b" (choice (list "a" "b") #:selected s #:name "x")))
  (let ([s (signal 0)]) (check-made-once s 2 (number-field (signal 5) #:min s #:max 9 #:name "x"))))
