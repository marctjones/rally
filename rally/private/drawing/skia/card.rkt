#lang racket/base
;; Frames on the graphics card that a host offers (drawing/card.rkt) for drawing/skia/backend.rkt, which loads this only when there is one
;; (layer 0). The Mac's are gpu.rkt's.
;;
;;   (make-card-frame backend wide high scale transparent?)   a frame of the card's kind, or #f: it is to be one of pixels
;;   (paint-card-frame f ws)       draws words (paint.rkt) on it. -> #f when the card was lost: another frame is needed
;;   (read-card-frame f)           its pixels, as a picture
;;
;; The first frame decides whether this process draws on the card, and the log says so once. One that is lost later is not tried again, and
;; every window goes on in memory. All of it is atomic, since the current context of OpenGL is the OS thread's, which Racket's threads share.
(require ffi/unsafe ffi/unsafe/atomic "../picture.rkt" (submod "../picture.rkt" stored) "../drawing-backend.rkt" "../card.rkt" "library.rkt" "paint.rkt")
(provide make-card-frame paint-card-frame read-card-frame)      ; loaded late, so plain names (base/late.rkt)

(define (say level fmt . args) (log-message (current-logger) level 'rally (apply format fmt args) #f))

(define ready 'not-yet)   ; then whether frames are made on the card
(define (ready?)
  (define c (offered-card))
  (when (and c (eq? ready 'not-yet))
    (define problem
      (cond [(not ((card-current! c))) "the OpenGL context cannot be used"]
            [(rs-card-open (card-load c) (card-any? c)) #f]
            [else (rs-problem)]))
    (set! ready (not problem))
    (cond [problem
           (lose-card!)
           (say 'info "Rally draws on the processor: ~a" problem)]
          [else
           (set-card-functions! show present unpresent)
           (say 'info "Rally draws on the graphics card: ~a" (rs-card-name))]))
  (eq? ready #t))
(define (lost! why)
  (when (eq? ready #t)
    (set! ready #f)
    (when (current!) (rs-card-close))
    (lose-card!)
    (say 'warning "Rally goes on drawing on the processor, since the graphics card cannot be used any more: ~a" why)))
(define (current!)
  (define c (offered-card))
  (and c ((card-current! c))))
;; Skia's calls need the context, and a collection or another thread must not come between.
(define-syntax-rule (on-card failed e)
  (call-as-atomic (lambda () (if (and (ready?) (current!)) e failed))))

(define (id-of f) (cast (frame-pointer f) _pointer _uintptr))
(define (make-card-frame backend wide high scale transparent?)
  (on-card #f
    (let ([id (rs-card-frame wide high)])
      (cond
        [(zero? id)
         (say 'info "a frame of ~a x ~a is drawn on the processor: ~a" wide high (rs-problem))
         #f]
        [else
         (define pointer (cast id _uintptr _pointer))
         ;; the collector sees a number and not the pixels behind it, twice at least: a window that is resized makes a frame for each size
         (define weight (make-phantom-bytes (* 8 wide high)))
         (register-finalizer pointer (lambda (p)
                                       (void/reference-sink weight)
                                       (call-as-atomic (lambda () (when (and (eq? ready #t) (current!)) (rs-card-forget id))))))
         (define f (frame backend wide high scale transparent? (card-kind (offered-card)) pointer #f #f))
         (define ws (make-words))
         (put-blank! ws (/ wide scale) (/ high scale) transparent?)
         (and (paint-card-frame f ws) f)]))))

(define (paint-card-frame f ws)
  (on-card #f
    (or (rs-card-paint (id-of f) (real->double-flonum (frame-scale f)) (words-data ws) (words-count ws))
        (begin (lost! (rs-problem)) #f))))

(define (read-card-frame f)
  (define wide (frame-wide f)) (define high (frame-high f))
  (stored->picture wide high (frame-scale f)
                   (or (on-card #f (rs-card-read (id-of f) wide high)) (error 'read-frame "the graphics card was lost"))))

(define (show f rects)
  (on-card #f
    (let-values ([(name fence held) (rs-card-show (id-of f) rects)])
      (cond [name (texture name fence rs-card-shown held)]
            [else (lost! (rs-problem)) #f]))))
(define (present window f rects)
  (on-card #f
    (or (rs-card-present window (id-of f) rects)
        (begin (lost! (rs-problem)) #f))))
(define (unpresent window) (on-card #f (rs-card-unpresent window)))
