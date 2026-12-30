#lang racket/base
;; Where and by whom what runs now was asked for (layer 1; rally #706, #700). Both hold for all that comes of the request on its thread, so
;; also for a program's own #:on-change when a client of the door sets a field, and not for what a timer or another thread does later.
;;
;;   (current-place)     an element, a window, a root, or a value of a framework's: where a command is run from. #f: nowhere that is known.
;;                       Several documents may be open, so a command that is declared once finds the one it is to change by it
;;   (current-author)    'person, or an author: (author kind name), kind 'script, 'client or 'extension. A client's name is its own word and proves
;;                       nothing, so it is there to be shown
;;   (call-at place thunk)   (call-as-author author thunk)
(require racket/contract/base (only-in "owner.rkt" check-program))
(provide
 author/c
 (contract-out
  [struct author ([kind (or/c 'script 'client 'extension)] [name string?])]
  [current-place (-> any/c)]
  [current-author (-> author/c)]
  [call-at (-> any/c (-> any) any)]
  [call-as-author (-> author/c (-> any) any)]))

(struct author (kind name) #:transparent)
(define author/c (or/c 'person author?))
(define place (make-parameter #f))
(define asker (make-parameter 'person))
(define (current-place) (place))
(define (current-author) (asker))
(define (call-at p thunk) (parameterize ([place p]) (thunk)))
(define (call-as-author a thunk)
  (check-program 'call-as-author)      ; an owner's code would say that another did it
  (parameterize ([asker a]) (thunk)))
