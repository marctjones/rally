#lang racket/base
;; The test kit (test.rkt, rally #141): finding by role and name, acting where a person could, and snapshots; the same
;; on the headless host and on a window of the headless window host.
(void (putenv "RALLY_HOST" "headless"))
(require rackunit racket/list
         "../test.rkt" "../signal.rkt" "../layout.rkt" "../root.rkt" "../accessibility.rkt" "../item-source.rkt"
         "../controls/simple.rkt" "../controls/menu.rkt" "../elements/text.rkt" "../elements/text-field.rkt"
         "../elements/list-view.rkt" "../elements/scroll-area.rkt" "../elements/signal-view.rkt"
         "../theme/default.rkt" "../host/headless.rkt" "../host/window.rkt")

(define (headless-of el) (make-headless el #:width 300 #:height 200 #:theme light-theme))
(define (window-of el) (open-window el #:width 300 #:height 200 #:theme light-theme #:menu-bar? #f))

(define ((form-works show))
  (define log '())
  (define (note v) (set! log (cons v log)))
  (define agreed (signal #f))
  (define t (show (column #:padding 8 #:gap 8
                          (text-field "" #:name "Name" #:on-change (lambda (v) (note v)))
                          (checkbox "I agree" #:checked? agreed #:on-change (lambda (v) (signal-set! agreed v)))
                          (row (button "OK" #:enabled? agreed #:action (lambda () (note 'ok)))
                               (button "Cancel" #:action (lambda () (note 'cancel)))))))
  (define ok (find t #:role 'button #:name "OK"))
  (check-equal? (find-all t #:role 'button #:states '(focused)) '())
  (check-not-false (memq 'disabled (accessibility-node-states (handle-node ok))))
  (click! ok)
  (check-equal? log '() "a disabled button does nothing")
  (click! (find t #:name "I agree"))
  (check-true (signal-ref agreed))
  (check-false (memq 'disabled (accessibility-node-states (handle-node ok))) "a handle is good after a change")
  (type! (find t #:role 'text-input) "Ann")
  (check-equal? log '("Ann" "An" "A") "typed a character at a time")
  (check-equal? (length (find-all t #:name "Name" #:value "Ann")) 1)
  (press! (find t #:name "Name") '(meta #\a))
  (type! t "B")
  (check-equal? (first log) "B" "Mod-A selected all")
  (press! ok #\space)
  (check-equal? (first log) 'ok)
  (act! (find t #:name #rx"^Can") 'press)
  (check-equal? (first log) 'cancel)
  (check-equal? (length (find-all t #:role 'button #:without '(disabled))) 2))
(test-case "a form, on the headless host" ((form-works headless-of)))
(test-case "a form, in a window" ((form-works window-of)))

(test-case "find says what there is; several matches are an error"
  (define t (headless-of (column (button "Save") (button "Save as"))))
  (check-exn #rx"nothing matches.*#:name \"Open\".*button \"Save as\"" (lambda () (find t #:name "Open")))
  (check-exn #rx"several match.*button \"Save\", button \"Save as\"" (lambda () (find t #:role 'button))))

(test-case "rows, which have no element of their own"
  (define chosen (signal 'a))
  (define t (headless-of (list-view #:source (list-source '(a b c)) #:height 120 #:name "Letters"
                                    #:selected chosen #:on-select (lambda (k) (signal-set! chosen k)))))
  (define letters (find t #:role 'list #:name "Letters"))
  (define b (find letters #:name "b"))
  (check-eq? (handle-element b) (handle-element letters))
  (click! b)
  (check-eq? (signal-ref chosen) 'b)
  (check-not-false (memq 'selected (accessibility-node-states (handle-node b)))))

(test-case "a context menu is found while it is open, and what is behind it cannot be clicked"
  (define done #f)
  (define t (headless-of (column (button "Behind")
                                 (button "Menu" #:context-menu (lambda () (menu (list (menu-item "Copy" (lambda () (set! done #t))))))))))
  (define behind (find t #:name "Behind"))
  (click! (find t #:name "Menu") #:button 'right)
  (check-exn #rx"in front" (lambda () (click! behind)))
  (define copy (find t #:name "Copy"))
  (click! copy)
  (check-true done)
  (check-exn #rx"no longer there.*menu-item \"Copy\"" (lambda () (handle-node copy))))

(test-case "what is scrolled away cannot be clicked"
  (define t (headless-of (scroll-area (apply column (for/list ([i 30]) (button (format "b~a" i)))))))
  (check-exn #rx"out of view" (lambda () (click! (find t #:name "b29"))))
  (check-not-exn (lambda () (click! (find t #:name "b0")))))

(test-case "errors say what cannot be done"
  (define t (headless-of (column (text "Hello") (button "Go"))))
  (check-exn #rx"does not take the focus" (lambda () (type! (find t #:name "Hello") "x")))
  (check-exn #rx"no such action.*press" (lambda () (act! (find t #:name "Go") 'expand))))

(test-case "a snapshot leaves out what a node does not have"
  (define on (signal #t))
  (define t (headless-of (column (text "Title") (checkbox "Wrap" #:checked? on))))
  (check-semantics-snapshot t '(group (label "Title") (checkbox "Wrap" #:states (checked))))
  (check-semantics-snapshot (find t #:name "Wrap") '(checkbox "Wrap" #:states (checked)))
  (check-exn exn:test:check? (lambda () (check-semantics-snapshot t '(group)))))

(test-case "a view that changes when it is clicked is there when click! returns"
  (define page (signal 'one))
  (define t (headless-of (signal-view page (lambda (p) (button (symbol->string p) #:action (lambda () (signal-set! page 'two)))))))
  (click! (find t #:name "one"))
  (check-equal? (length (find-all t #:name "two")) 1))

(test-case "a change the test itself made shows at the next look"
  (define label (signal "before"))
  (define t (headless-of (text label)))
  (define l (find t #:role 'label))
  (signal-set! label "after")
  (check-equal? (accessibility-node-name (handle-node l)) "after"))
