#lang racket/base
;; The headless host (layer 3; design §5 and §11): a Rally tree in an offscreen bitmap, with input
;; injected by the test. What a test drives here is what a window drives: the same root, the same
;; frame, the same painters. racket/draw only.
;;
;;   (make-headless el #:width w #:height h #:scale s #:theme t #:clock now)  -> headless
;;       now: the time in ms, for a test to set, by which transitions run; without one a change shows at once
;;   (headless-frame! hl)      one frame: style, layout, paint the damage; -> the damage painted
;;   (headless-bitmap hl)      the backing bitmap (w*s x h*s pixels)
;;   (headless-click! hl x y) (headless-move! hl x y) (headless-key! hl key #:mods m)
;;   (headless-right-click! hl x y)   a right-button press and release (a context menu)
;;   (headless-tick! hl ms)    time passes: ms after the last input, the root's deadlines run
;;   (headless-resize! hl w h) (headless-root hl)
;;
;; Each input runs a frame after it, as a window's event loop would.
(require racket/contract/base racket/class racket/draw "../geom.rkt" "../gfx.rkt" "../theme.rkt" "../private/element.rkt" "../root.rkt"
         (only-in "../signal.rkt" run-posted-signals!) (only-in "../keys.rkt" key/c))
(define size/c (and/c real? (not/c negative?)))
(define damage/c (listof rect?))
(define (at/c) (-> headless? real? real? damage/c))
(provide
 (contract-out
  [make-headless (->* (element?) (#:width size/c #:height size/c #:scale (and/c real? positive?) #:theme (or/c #f theme/c)
                                        #:clock (or/c #f (-> real?)))
                      headless?)]
  [headless? (-> any/c boolean?)]
  [headless-root (-> headless? root?)]
  [headless-bitmap (-> headless? (is-a?/c bitmap%))]
  [headless-frames (-> headless? exact-nonnegative-integer?)]
  [headless-frame! (-> headless? damage/c)]
  [headless-paint-all! (-> headless? void?)]
  [headless-resize! (->* (headless? size/c size/c) ((and/c real? positive?)) damage/c)]
  [headless-move! (at/c)]
  [headless-down! (at/c)]
  [headless-up! (at/c)]
  [headless-click! (at/c)]
  [headless-right-click! (at/c)]
  [headless-tick! (-> headless? real? damage/c)]
  [headless-key! (->* (headless? key/c) (#:mods (listof symbol?)) any)]))

(struct headless (root [bitmap #:mutable] [frames #:mutable]))

(define (backing w h scale) (make-bitmap (max 1 w) (max 1 h) #f #:backing-scale scale))

(define (make-headless el #:width [w 400] #:height [h 300] #:scale [scale 1] #:theme [theme #f] #:clock [clock #f])
  (define r (make-root el #:width w #:height h #:scale scale #:theme theme #:clock clock))
  (define hl (headless r (backing w h scale) 0))
  (headless-frame! hl)
  hl)

(define (paint! hl rects)
  (root-paint! (headless-root hl) (image-gfx (headless-bitmap hl)) rects))

(define (headless-frame! hl)
  (run-posted-signals!)   ; what other threads posted, as a host's loop sets it before a frame
  (define d (root-frame! (headless-root hl)))
  (set-headless-frames! hl (add1 (headless-frames hl)))
  (paint! hl d)
  d)
(define (headless-paint-all! hl)
  (define r (headless-root hl))
  (root-frame! r)
  (paint! hl (list (rect 0 0 (root-width r) (root-height r)))))

(define (headless-resize! hl w h [scale (root-scale (headless-root hl))])
  (root-resize! (headless-root hl) w h scale)
  (set-headless-bitmap! hl (backing w h scale))
  (headless-frame! hl))

(define (headless-move! hl x y) (root-pointer! (headless-root hl) 'pointer-move x y) (headless-frame! hl))
(define (headless-down! hl x y) (root-pointer! (headless-root hl) 'pointer-down x y) (headless-frame! hl))
(define (headless-up! hl x y) (root-pointer! (headless-root hl) 'pointer-up x y) (headless-frame! hl))
(define (headless-right-click! hl x y)
  (headless-move! hl x y)
  (root-pointer! (headless-root hl) 'pointer-down x y #:button 'right) (headless-frame! hl)
  (root-pointer! (headless-root hl) 'pointer-up x y #:button 'right) (headless-frame! hl))
(define (headless-tick! hl ms)
  (root-tick! (headless-root hl) (+ (current-inexact-milliseconds) ms))
  (headless-frame! hl))
(define (headless-click! hl x y)
  (headless-move! hl x y) (headless-down! hl x y) (headless-up! hl x y))
(define (headless-key! hl key #:mods [mods '()])
  (begin0 (root-key! (headless-root hl) 'key-down key #:mods mods)
          (root-key! (headless-root hl) 'key-up key #:mods mods)
          (headless-frame! hl)))
