#lang racket/base
;; What an element shows while it changes (layer 3; docs/DESIGN.md §6, "Motion"; rally #32). A resolved style says
;; where a look is going and is shared by every element in that state, so what is on the way there is kept here, in the
;; element's own data. For authors of elements; a control's painter gets the look in between from element-look
;; (paint-kit/base.rkt) and does nothing for it.
;;
;;   (moving-look el part target #:draws d)   target, el's look (or a part's) as its style has it now, with what its
;;       'transition covers on the way from what was shown before
;;   (motion-value el name v #:part p #:draws d #:affects kinds)   v, a number or a colour that no style says (a
;;       knob's place), on the way from what it was. The 'transition of el's style, or its part p's, that covers name says how
;;   (motion-value! el name v)   v is what it is now, with nothing on the way: what motion-value goes from next
;;   (motion-takes-time? el name #:part p)   whether a change of name would be on its way for a while, now that no frame is being made
;;   (motion-phase el name #:part p #:draws d)   for what goes round for as long as it shows: from 0 to 1 in the
;;       transition's time and again; #f when nothing may move, and the painter draws a still picture
;;
;; Called in a painter or a layout. The time is the frame's (element-frame-time), one for all of a frame. While something is
;; not there yet, d, the element that draws by it (el unless given), is marked for the next frame; one that is not
;; painted asks for none. Outside a frame, in a root with no clock, and under a theme with 'reduced-motion?, the answer is where it goes.
(require "../base/contract.rkt" "../drawing/motion.rkt" "../drawing/theme.rkt" "../mechanisms/style.rkt" "../tree/property.rkt" "../tree/element.rkt" "../drawing/on-the-way.rkt" "root.rkt")
(define affects/c (listof (or/c 'measure 'arrange 'paint)))
(provide
 (contract-out
  [moving-look (->* (element? (or/c #f symbol?) (and/c hash? immutable?)) (#:draws element?) (and/c hash? immutable?))]
  [motion-value (->* (element? symbol? any/c) (#:part (or/c #f symbol?) #:draws element? #:affects affects/c) any/c)]
  [motion-value! (-> element? symbol? any/c void?)]
  [motion-takes-time? (->* (element? symbol?) (#:part (or/c #f symbol?)) boolean?)]
  [motion-phase (->* (element? symbol?) (#:part (or/c #f symbol?) #:draws element?) (or/c #f real?))]))

(define (table el key) (hash-ref! (element-data el) key make-hasheq))

(define (moving-look el part target #:draws [d el])
  (define spec (hash-ref target 'transition #f))
  (define now (and spec (element-frame-time el)))
  (cond
    [(not now) target]
    [else
     (define tracks (table el 'moving-looks))
     (define t (track-toward (hash-ref tracks part #f) (element-theme el) target now))
     (hash-set! tracks part t)
     (define-values (look names) (track-now t now))
     (for ([name (in-list names)]) (element-animate! d (affects-of el name)))
     look]))

;; What a change of el's look property marks; one that only a part's rules name is the painter's.
(define (affects-of el name)
  (define p (type-property (element-type el) name))
  (define kinds (if p (filter (lambda (k) (memq k '(measure arrange paint))) (property-spec-affects p)) '()))
  (if (null? kinds) '(paint) kinds))

;; The transition that covers name in the style of el or of its part.
(define (transition-of-part el part name)
  (define-values (app own)
    (resolve-look (element-theme el) (or (property el 'style) (element-type-name (element-type el))) part
                  (element-style-states el) (property el 'style-class)))
  (transition-for (hash-ref app 'transition (lambda () (hash-ref own 'transition #f))) name))

(define (motion-value el name v #:part [part #f] #:draws [d el] #:affects [affects '(paint)])
  (define now (element-frame-time el))
  (cond
    [(not now) v]
    [else
     (define tracks (table el 'moving-values))
     (define was (hash-ref tracks name #f))        ; where it was going, and its run
     (define old (if was (car was) v))
     (define old-run (and was (cdr was)))
     (define r (and (or old-run (not (equal? old v)))
                    (run-toward old-run old v (element-theme el) (transition-of-part el part name) name now)))
     (unless (and was (not r) (not old-run) (equal? old v)) (hash-set! tracks name (cons v r)))
     (cond [r (element-animate! d affects) (run-now r now)] [else v])]))

(define (motion-value! el name v) (hash-set! (table el 'moving-values) name (cons v #f)))
(define (motion-takes-time? el name #:part [part #f])
  (define t (and (element-may-move? el) (transition-of-part el part name)))
  (and t (> (duration-in (element-theme el) t) 0)))

(define (motion-phase el name #:part [part #f] #:draws [d el])
  (define now (element-frame-time el))
  (define t (and now (transition-of-part el part name)))
  (define ms (if t (duration-in (element-theme el) t) 0))
  (cond
    [(> ms 0)
     (define start (hash-ref! (table el 'moving-phases) name now))
     (define past (/ (- now start) ms))
     (element-animate! d '(paint))
     (ease (transition-easing t) (max 0 (min 1 (- past (floor past)))))]
    [else #f]))
