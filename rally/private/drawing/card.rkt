#lang racket/base
;; The graphics card as a host other than the Mac's offers it to the drawing backend (layer 0). The host has the system's side of it, the
;; backend draws, and what is here is all that one knows of the other.
;;
;;   (offer-card! c)            the host has one, and its windows can show frames of the kind (card-kind c). Before the first frame
;;   (offered-card)             that one, or #f: none was offered, or it was lost
;;   (lose-card!)               from now on there is none: what draws goes on in memory
;;   (card kind current! load any? own)
;;     kind                     'gl: OpenGL
;;     (current!)              makes the host's context the current one, before any call that draws. -> whether it could
;;     load                     a pointer to a C function that gives an OpenGL function by its name
;;     any?                     whether a driver that draws on the processor will do, as in tests
;;     own                      the host's
;;   (set-card-shower! show)    by the backend: how a host gets a texture of a frame
;;   (card-texture f rects)     what the frame f holds, as a texture to show, or #f when the card was lost. rects: what has changed since the last
;;                              call for this frame, #(left top right bottom) in whole pixels. -> (texture name fence done held): the OpenGL
;;                              names of the texture and of the fence to wait for, and a C function to call with held once the
;;                              texture is not shown any more
(require racket/contract/base (only-in ffi/unsafe cpointer?) "drawing-backend.rkt")
(provide
 (contract-out
  [struct card ([kind symbol?] [current! (-> boolean?)] [load cpointer?] [any? boolean?] [own any/c])]
  [offer-card! (-> card? void?)]
  [offered-card (-> (or/c #f card?))]
  [lose-card! (-> void?)]
  [struct texture ([name exact-nonnegative-integer?] [fence (or/c #f cpointer?)] [done cpointer?] [held cpointer?])]
  [set-card-shower! (-> procedure? void?)]
  [card-texture (-> frame? (listof vector?) (or/c #f texture?))]))

(struct card (kind current! load any? own))
(struct texture (name fence done held))
(define offered #f)
(define (offered-card) offered)
(define (offer-card! c) (set! offered c))
(define (lose-card!) (set! offered #f))
(define shower #f)
(define (set-card-shower! show) (set! shower show))
(define (card-texture f rects) (and offered shower (shower f rects)))
