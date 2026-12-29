#lang racket/base
;; A misspelt option of a constructor is an error while the module compiles (base/option-names.rkt, #346), for elements and controls,
;; Rally's and a program's own; and a constructor is a procedure wherever it is not applied.
(require rackunit syntax/macro-testing racket/contract/base "../rally/main.rkt" "../rally/transfer.rkt" (except-in "../rally/element.rkt" focused?) (only-in "../rally-kit/badge.rkt" badge)
         (prefix-in draw: (only-in "../rally/draw.rkt" font)) (prefix-in editor: (only-in "../rally/editor.rkt" completion completions)))

(define-element dial #:properties (properties [value 0 paint #:contract real?]))
(define-control meter dial-type #:without '(value) (properties [unit "kg" #:contract string?])
  (lambda (opts pass) (pass dial #:value 1)))
(define-properties shared [depth 0] [colour 'red])
(define-element block #:properties (append shared look-properties))
;; one whose properties say no names is not checked until it runs
(define computed-properties (list-tail (properties [depth 0] [size 1]) 0))
(define-element loose #:properties computed-properties)

(define-syntax-rule (refused rx form) (check-exn rx (lambda () (convert-compile-time-error form))))

(test-case "the error names the option that was meant"
  (refused #rx"button: no option #:acton; did you mean #:action[?]" (button "Save" #:acton void))
  (refused #rx"button: no option #:enabled; did you mean #:enabled[?][?]" (button "Save" #:enabled #f))
  (refused #rx"column: no option #:orientation" (column #:orientation 'vertical))
  (refused #rx"checkbox: no option #:chekced[?]; did you mean #:checked[?][?]" (checkbox "Keep" #:chekced? #t))
  (refused #rx"badge: no option #:msot; did you mean #:most[?]" (badge 3 #:msot 9))
  (refused #rx"dial: no option #:vlaue; did you mean #:value[?]" (dial #:vlaue 1))
  (refused #rx"meter: no option #:value\n" (meter #:value 1))
  (refused #rx"block: no option #:color; did you mean #:colour[?]" (block #:color 'red)))

(test-case "every option an element has is taken: its own, the look, the common ones and the key"
  (check-true (element? (button "Save" #:key 'save #:grow 1 #:theme #f #:background 'accent)))
  (check-equal? (property (block #:depth 2 #:radius 3) 'depth) 2)
  (check-true (element? (meter #:unit "g" #:tooltip "Weight"))))

(test-case "elsewhere it is the procedure"
  (check-equal? (map button-text (map button '("a" "b"))) '("a" "b"))
  (check-true (constructor? meter))
  (check-equal? (property (apply dial #:value 3 '()) 'value) 3)
  (check-exn #rx"does not expect an argument with given keyword" (lambda () (loose #:dpeth 1))))

;; #404
(test-case "an error names what the program called"
  (define-syntax-rule (says rx e) (check-exn (lambda (x) (regexp-match? rx (exn-message x))) (lambda () e)))
  (says #rx"^column: " (column 5)) (says #rx"^row: " (row 5)) (says #rx"^column: " (column #:gap 'wide))
  (says #rx"^font: " (draw:font 'x)) (says #rx"^drag-data: " (drag-data 1))
  (says #rx"^completion: " (editor:completion 1)) (says #rx"^completions: " (editor:completions 1)))
