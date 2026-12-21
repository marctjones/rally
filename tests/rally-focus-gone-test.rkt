#lang racket/base
;; What the root holds of an element that leaves its tree (rally #157): the focus, the hover and the
;; pointer capture are let go, whichever container took the element out.
(module+ test
  (require rackunit "../element.rkt" "../layout.rkt" "../signal.rkt" "../root.rkt" "../host/headless.rkt"
           "../elements/text-field.rkt" "../elements/button.rkt" "../elements/signal-view.rkt"
           "../view-data.rkt" "../controls/data-view.rkt" "../theme/default.rkt")

  (define (find top pred) (findf* pred (cons top (element-descendants top))))
  (define (findf* pred els) (for/first ([e (in-list els)] #:when (pred e)) e))
  (define (field? e) (eq? (element-type e) text-field-type))

  ;; el, focused in a window of its own, is taken out by (change!)
  (define (check-let-go top change!)
    (define s (make-headless top #:theme light-theme))
    (define r (headless-root s))
    (headless-frame! s)
    (define old (find top field?))
    (root-focus! r old)
    (check-eq? (root-focused r) old)
    (change!)
    (headless-frame! s)
    (check-false (element-root-of old) "it left the tree")
    (check-false (root-focused r))
    (check-false (has-state? old 'focused))
    (check-false (root-caret-rect r))
    (check-false (root-text-input! r 'commit "x") "nothing takes the text")
    ;; Tab starts over in the tree that is there
    (root-key! r 'key-down 'tab)
    (check-pred element? (root-focused r)))

  (test-case "signal-view"
    (define mode (signal 'edit))
    (check-let-go (column (signal-view mode (lambda (m) (if (eq? m 'edit) (text-field) (button "Edit")))) (button "Other"))
                  (lambda () (signal-set! mode 'view))))

  (test-case "keyed-view"
    (define names (signal '("a" "b")))
    (check-let-go (column (keyed-view names (lambda (n) (text-field #:key n)) #:key values) (button "Other"))
                  (lambda () (signal-set! names '("b")))))

  (test-case "data-view: a description without the field"
    (define v (signal (column/data (field/data #:key 'name) (button/data "Save" #:key 'save))))
    (check-let-go (data-view v #:on-event void)
                  (lambda () (signal-set! v (column/data (button/data "Save" #:key 'save))))))

  (test-case "an element taken out and put back before the frame keeps the focus"
    (define f (text-field))
    (define a (column f)) (define b (column))
    (define s (make-headless (column a b) #:theme light-theme))
    (define r (headless-root s))
    (headless-frame! s)
    (root-focus! r f)
    (remove-child! a f)
    (check-false (root-focused r) "not in the tree now")
    (append-child! b f)
    (headless-frame! s)
    (check-eq? (root-focused r) f)
    (check-true (has-state? f 'focused)))

  (test-case "the hover and the capture"
    (define clicked 0)
    (define b (button "Go" #:action (lambda _ (set! clicked (add1 clicked)))))
    (define top (column b))
    (define s (make-headless top #:theme light-theme))
    (define r (headless-root s))
    (headless-frame! s)
    (root-pointer! r 'pointer-move 5 5)
    (root-pointer! r 'pointer-down 5 5)
    (check-pred element? (root-hovered r))
    (remove-child! top b)
    (check-false (root-hovered r))
    (headless-frame! s)
    (root-pointer! r 'pointer-up 5 5)
    (check-equal? clicked 0)
    (check-equal? (for*/list ([e (in-list (cons b (element-descendants b)))]
                              [st (in-list '(hover pressed focused))] #:when (has-state? e st)) st)
                  '())))
