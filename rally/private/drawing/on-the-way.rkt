#lang racket/base
;; A set of values on the way to where they go (layer 0; docs/DESIGN.md §6, "Motion"; rally #32, #21): the step that
;; moving.rkt, for what a painter draws by, and root.rkt, for the shadow and the opacity it draws itself, both take.
;; Pure: the time and the track kept from last time are given.
;;
;;   (track-toward was theme target now)   the track to keep: target is a hash from names to values, with its own
;;       'transition; was, the track of last time or #f. A first showing and a new theme are there at once
;;   (track-from theme target)   a track that has been at target for as long as it is there
;;   (track-now t now)    -> target with what is between, and the names that are not there yet
;;   (track-without t name)   t as if name were seen for the first time by the next track-toward: it is there at once
;;   (run-toward was old new theme spec name now)   one value's: the run under way, or #f when it is there
;;   (run-now r now)      what it is now
;;   (duration-in theme t)   a transition's ms: 0 when the theme says 'reduced-motion?
(require "../base/contract.rkt" "motion.rkt" "theme.rkt")
(define values/c (and/c hash? immutable?))
(provide
 (contract-out
  [track? (-> any/c boolean?)]
  [track-toward (-> (or/c #f track?) theme? values/c real? track?)]
  [track-from (-> theme? values/c track?)]
  [track-now (-> track? real? (values values/c (listof symbol?)))]
  [track-without (-> track? symbol? track?)]
  [run? (-> any/c boolean?)]
  [run-toward (-> (or/c #f run?) any/c any/c theme? transition-value/c symbol? real? (or/c #f run?))]
  [run-now (-> run? real? any/c)]
  [duration-in (-> theme? transition? (>=/c 0))]))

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
(define (run-toward was old new theme spec name now)
  (cond
    [(equal? old new) (and was (not (run-over? was now)) was)]
    [else
     (define t (transition-for spec name))
     (define ms (if t (* (duration-in theme t) (easing-span (transition-easing t))) 0))
     (define from (if was (run-now was now) old))
     (and (> ms 0) (mixable? from new) (run from new now ms (transition-easing t)))]))

(define (track-toward was theme target now)
  (define spec (hash-ref target 'transition #f))
  (define runs
    (if (and was (eq? (track-theme was) theme))
        (for/fold ([runs still]) ([(name v) (in-hash target)])
          (define r (run-toward (hash-ref (track-runs was) name #f) (hash-ref (track-target was) name v) v theme spec name now))
          (if r (hash-set runs name r) runs))
        still))
  (track theme target runs))
(define (track-from theme target) (track theme target still))
(define (track-without t name) (track (track-theme t) (hash-remove (track-target t) name) (hash-remove (track-runs t) name)))
(define (track-now t now)
  (for/fold ([shown (track-target t)] [names '()]) ([(name r) (in-hash (track-runs t))])
    (values (hash-set shown name (run-now r now)) (cons name names))))
