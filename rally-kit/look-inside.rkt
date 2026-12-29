#lang racket/base
;; What failed in a program's code, opened (rally #656): what was raised with the calls that led there, as a tree of values, and beside it the
;; inspector with the element whose code it was. For #:look-inside of rally-kit/failure-bar.
;;
;;   (failure-bar failed #:look-inside look-inside)
;;
;; It shows the program's data and where its code is, so it is for whoever writes the program, or for people that it trusts with that.
(require racket/contract/base "../rally/main.rkt" "../rally/element.rkt" "../rally/dev.rkt" "../rally/owners.rkt" "failure-bar.rkt" "value-view.rkt" "words.rkt")
(provide (contract-out [look-inside (-> failure? window?)] [failure-facts (-> failure? hash?)]))

;; What there is to say of one: its parts by their names
(define (failure-facts f)
  (define i (failure-invocation f))
  (define el (invocation-element i))
  (define owner (invocation-owner i))
  (define fault (failure-fault f))
  (define made (and (element? el) (pair? (element-sources el)) (srcloc->string (car (element-sources el)))))
  (for/hash ([(name v) (in-hash (hash 'raised (failure-raised f) 'called-for (invocation->string i) 'in-element el 'made-at made 'part-of (and owner (owner-name owner))
                                   'at-fault (cond [fault (owner-name fault)] [owner (kit-word 'the-program)] [else #f])))] #:when v)
    (values (string->symbol (kit-word name)) v)))

(define (look-inside f)
  (define el (invocation-element (failure-invocation f)))
  (define r (and (element? el) (element-root-of el)))
  (when r (open-inspector r #:at el))
  (open-window (value-view (failure-facts f) #:grow 1) #:title (kit-word 'inside (failure-title f)) #:width 640 #:height 420 #:menu-bar? #f))
