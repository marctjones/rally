#lang racket/base
;; The graphics card as a host other than the Mac's offers it to the drawing backend (layer 0). The host has the system's side of it, the
;; backend draws, and what is here is all that one knows of the other.
;;
;;   (card-wanted)              by RALLY_GPU. 'card: a graphics card where there is one, unless the variable says otherwise. on, 'asked: the driver is asked even where no
;;                              card is seen. any, 'any: also a driver that draws on the processor, for tests. off, #f
;;   (no-card why)              tells the log that windows are drawn on the processor. -> #f
;;   (offer-card! c)            the host has one, and its windows can show frames of the kind (card-kind c). Before the first frame
;;   (offered-card)             that one, or #f: none was offered, or it was lost
;;   (lose-card!)               from now on there is none: what draws goes on in memory
;;   (card kind current! load any? own)
;;     kind                     'gl: OpenGL, or 'd3d: Direct3D 12
;;     (current!)              makes the host's context the current one, before any call that draws. -> whether it could
;;     load                     a pointer to a C function that gives an OpenGL function by its name, or #f
;;     any?                     whether a driver that draws on the processor will do, as in tests
;;     own                      the host's
;;   (set-card-functions! texture present unpresent)     by the backend: what these three do
;;   (card-texture f rects)     what the frame f holds, as an OpenGL texture for the host to show, or #f when the card was lost. rects: what has changed since the last
;;                              call for this frame, #(left top right bottom) in whole pixels. -> (texture name fence done held): the names
;;                              of the texture and of the fence to wait for, and a C function to call with held once the texture is not shown any more
;;   (card-present! window f rects)   shows the frame f in a window of Windows', whose handle this is. -> #f when the card was lost
;;   (card-unpresent! window)   that window goes, or shows pixels of its own from now on
;;   (changed-pixels f damage)  such rects, of rectangles in units
(require racket/contract/base racket/math (only-in ffi/unsafe cpointer?) "../base/geom.rkt" "drawing-backend.rkt")
(define rects/c (listof (vector/c exact-integer? exact-integer? exact-integer? exact-integer?)))
(provide
 (contract-out
  [struct card ([kind (or/c 'gl 'd3d)] [current! (-> boolean?)] [load (or/c #f cpointer?)] [any? boolean?] [own any/c])]
  [card-wanted (-> (or/c #f 'card 'asked 'any))]
  [no-card (-> string? #f)]
  [offer-card! (-> card? void?)]
  [offered-card (-> (or/c #f card?))]
  [lose-card! (-> void?)]
  [struct texture ([name exact-nonnegative-integer?] [fence (or/c #f cpointer?)] [done cpointer?] [held cpointer?])]
  [set-card-functions! (-> procedure? procedure? procedure? void?)]
  [card-texture (-> frame? rects/c (or/c #f texture?))]
  [card-present! (-> cpointer? frame? rects/c boolean?)]
  [card-unpresent! (-> cpointer? void?)]
  [changed-pixels (-> frame? (listof rect?) rects/c)]))

(struct card (kind current! load any? own))
(struct texture (name fence done held))
(define (card-wanted)
  (case (getenv "RALLY_GPU")
    [("off") #f]
    [("on") 'asked]
    [("any") 'any]
    [else 'card]))
(define (no-card why)
  (log-message (current-logger) 'info 'rally (format "Rally draws on the processor: ~a" why) #f)
  #f)
(define offered #f)
(define (offered-card) offered)
(define (offer-card! c) (set! offered c))
(define (lose-card!) (set! offered #f))
(define-values (texture-of present! unpresent!) (values (lambda (f rects) #f) (lambda (window f rects) #f) void))
(define (set-card-functions! t p u) (set!-values (texture-of present! unpresent!) (values t p u)))
(define (card-texture f rects) (texture-of f rects))
(define (card-present! window f rects) (present! window f rects))
(define (card-unpresent! window) (void (unpresent! window)))

(define (changed-pixels f damage)
  (define s (frame-scale f)) (define wide (frame-wide f)) (define high (frame-high f))
  (for*/list ([d (in-list damage)]
              [r (in-value (vector (max 0 (exact-floor (* s (rect-x d)))) (max 0 (exact-floor (* s (rect-y d))))
                                   (min wide (exact-ceiling (* s (rect-right d)))) (min high (exact-ceiling (* s (rect-bottom d))))))]
              #:when (and (< (vector-ref r 0) (vector-ref r 2)) (< (vector-ref r 1) (vector-ref r 3))))
    r))
