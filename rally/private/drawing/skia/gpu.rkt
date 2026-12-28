#lang racket/base
;; Frames on the Mac's GPU for drawing/skia/backend.rkt, which loads this only when a host can show them (layer 0, macOS only; rally
;; #374, #375).
;;
;;   (make-gpu-frame backend wide high scale transparent?)   a frame of the kind metal, or #f: it is to be one of pixels
;;   (paint-gpu-frame f ws)       draws words (paint.rkt) on it. -> #f when the GPU was lost: another frame is needed
;;   (read-gpu-frame f)           its pixels, as a picture
;;
;; The first frame decides whether this process draws on the GPU, and the log says so once: not with RALLY_GPU=off, without
;; a GPU, or with one that Skia cannot use. One that is lost later is not tried again, and every window goes on in memory.
(require racket/match
         "../../base/geom.rkt" "../picture.rkt" (submod "../picture.rkt" stored) "../drawing-backend.rkt" "../metal.rkt" "library.rkt" "paint.rkt")
(provide make-gpu-frame paint-gpu-frame read-gpu-frame)      ; loaded late, so plain names (base/late.rkt)

;; Skia takes the frame's pointer for a texture of Metal's: any other frame would end the program.
(define (check-gpu-frame who f)
  (unless (and (frame? f) (eq? (frame-kind f) 'metal)) (raise-argument-error who "a frame on the GPU" f)))

(define (say level fmt . args) (log-message (current-logger) level 'rally (apply format fmt args) #f))

(define ready 'not-yet)   ; then whether frames are made on the GPU
(define (ready?)
  (when (eq? ready 'not-yet)
    (define problem
      (match (getenv "RALLY_GPU")
        ["off" "RALLY_GPU is off"]
        [(or #f "" "on")
         (match (metal)
           [(cons device queue) (and (not (rs-gpu-open device queue)) (rs-problem))]
           [#f "there is no GPU that Metal can use"])]
        [other (format "RALLY_GPU is ~s, and can be on or off" other)]))
    (set! ready (not problem))
    (if problem
        (say 'info "Rally draws on the processor: ~a" problem)
        (say 'info "Rally draws on the GPU")))
  ;; the host finds it lost when it cannot show a frame
  (when (and ready (not (metal))) (lost! "a frame could not be copied to the window"))
  ready)
(define (lost! why)
  (when ready
    (set! ready #f)
    (lose-metal!)
    (rs-gpu-close)
    (say 'warning "Rally goes on drawing on the processor, since the GPU cannot be used any more: ~a" why)))

(define (make-gpu-frame backend wide high scale transparent?)
  (define texture (and (ready?) (make-texture wide high)))
  (define f (and texture (frame backend wide high scale transparent? 'metal texture #f #f)))
  ;; as a frame of pixels is to begin with: clear, or white when nothing can be seen through it
  (define all (rect 0 0 (/ wide scale) (/ high scale)))
  (define ws (make-words))
  (if transparent? (put-clear! ws all) (put-list! ws (list (vector 'fill-rect "white" 0 0 (rect-w all) (rect-h all)))))
  (and f (paint-gpu-frame f ws) f))

(define (paint-gpu-frame f ws)
  (check-gpu-frame 'paint-gpu-frame f)
  (and (ready?)
       (or (rs-gpu-paint (frame-pointer f) (frame-wide f) (frame-high f) (real->double-flonum (frame-scale f)) (words-data ws) (words-count ws))
           (begin (lost! (rs-problem)) #f))))

(define (read-gpu-frame f)
  (check-gpu-frame 'read-gpu-frame f)
  (define wide (frame-wide f)) (define high (frame-high f))
  (stored->picture wide high (frame-scale f) (rs-gpu-read (frame-pointer f) wide high)))
