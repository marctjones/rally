#lang racket/base
;; What an element shows while it changes (layer 3; docs/DESIGN.md §6, "Motion"; rally #32). A resolved style says
;; where a look is going and is shared by every element in that state, so what is on the way there is kept here, in the
;; element's own data. For authors of elements; a control's painter gets the look in between from element-look
;; (controls/base.rkt) and does nothing for it.
;;
;;   (moving-look el part target #:draws d)   target, el's look (or a part's) as its style has it now, with what its
;;       'transition covers on the way from what was shown before
;;   (motion-value el name v #:part p #:draws d #:affects kinds)   v, a number or a colour that no style says (a
;;       knob's place), on the way from what it was. The 'transition of el's style, or its part p's, that covers name says how
;;   (motion-phase el name #:part p #:draws d)   for what goes round for as long as it shows: from 0 to 1 in the
;;       transition's time and again; #f when nothing may move, and the painter draws a still picture
;;
;; Called in a painter or a layout. The time is the frame's (element-frame-time), one for all of a frame. While something is
;; not there yet, d, the element that draws by it (el unless given), is marked for the next frame; one that is not
;; painted asks for none. Outside a frame, in a root with no clock, and under a theme with 'reduced-motion?, the answer is where it goes.
(require racket/contract/base "motion.rkt" "theme.rkt" "style.rkt" "property.rkt" "private/element.rkt" "root.rkt")
(define affects/c (listof (or/c 'measure 'arrange 'paint)))
(provide
 (contract-out
  [moving-look (->* (element? (or/c #f symbol?) (and/c hash? immutable?)) (#:draws element?) (and/c hash? immutable?))]
  [motion-value (->* (element? symbol? any/c) (#:part (or/c #f symbol?) #:draws element? #:affects affects/c) any/c)]
  [motion-phase (->* (element? symbol?) (#:part (or/c #f symbol?) #:draws element?) (or/c #f real?))]))

;; One change under way, from the time `start` for `ms`.
(struct run (from to start ms easing))
(define (run-over? r now) (>= now (+ (run-start r) (run-ms r))))
(define (run-now r now)
  (if (run-over? r now)
      (run-to r)
      (interpolate (run-from r) (run-to r) (ease (run-easing r) (max 0 (/ (- now (run-start r)) (run-ms r)))))))

;; What a look was last seen going to, under which theme, and its runs by property.
(struct track (theme target runs))
(define still (hasheq))

(define (duration-in theme t)
  (define d (transition-duration t))
  (cond [(theme-axis theme 'reduced-motion?) 0] [(symbol? d) (theme-metric theme d)] [else d]))

;; The run for a property that went to `old` and now goes to `new`, or #f when it is there at once. A turn on the way
;; starts from what is on screen.
(define (next-run was old new theme spec name now)
  (cond
    [(equal? old new) (and was (not (run-over? was now)) was)]
    [else
     (define t (transition-for spec name))
     (define ms (if t (duration-in theme t) 0))
     (define from (if was (run-now was now) old))
     (and (> ms 0) (mixable? from new) (run from new now ms (transition-easing t)))]))

(define (table el key) (hash-ref! (element-data el) key make-hasheq))

(define (moving-look el part target #:draws [d el])
  (define spec (hash-ref target 'transition #f))
  (define now (and spec (element-frame-time el)))
  (cond
    [(not now) target]
    [else
     (define theme (element-theme el))
     (define tracks (table el 'moving-looks))
     (define was (hash-ref tracks part #f))
     (define runs
       (if (and was (eq? (track-theme was) theme))   ; a first showing and a new theme are at once
           (for/fold ([runs still]) ([(name v) (in-hash target)])
             (define r (next-run (hash-ref (track-runs was) name #f) (hash-ref (track-target was) name v) v theme spec name now))
             (if r (hash-set runs name r) runs))
           still))
     (hash-set! tracks part (track theme target runs))
     (for/fold ([look target]) ([(name r) (in-hash runs)])
       (element-animate! d (affects-of el name))
       (hash-set look name (run-now r now)))]))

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
     (define was (hash-ref tracks name #f))
     (define old (if was (track-target was) v))
     (define old-run (and was (track-runs was)))
     (define r (and (or old-run (not (equal? old v)))
                    (next-run old-run old v (element-theme el) (transition-of-part el part name) name now)))
     (unless (and was (not r) (not old-run) (equal? old v)) (hash-set! tracks name (track #f v r)))
     (cond [r (element-animate! d affects) (run-now r now)] [else v])]))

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
