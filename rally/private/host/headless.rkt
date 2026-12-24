#lang racket/base
;; The headless host (layer 3; design §5 and §11): a Rally tree on an offscreen frame, with input
;; injected by the test. What a test drives here is what a window drives: the same root, the same
;; frame, the same painters. no window.
;;
;;   (make-headless el #:width w #:height h #:scale s #:theme t #:clock now)  -> headless
;;       now: the time in ms, for a test to set, by which transitions run; without one a change shows at once
;;       #:menus controls/menu.rkt's menus, for a tree that opens menus (runtime/menu-service.rkt); rally/test's has them
;;   (headless-frame! hl)      one frame: style, layout, paint the damage; -> the damage painted
;;   (headless-picture hl)     what the window would show, a picture (w*s x h*s pixels)
;;   (headless-click! hl x y) (headless-move! hl x y) (headless-key! hl key #:mods m)
;;   (headless-right-click! hl x y)   a right-button press and release (a context menu)
;;       each of these, and headless-down! and headless-up!, takes #:mods, the keys held meanwhile: '(meta) for Command.
;;       move!, down! and up! also take #:device, 'touch for a finger, and #:id, which finger it is
;;   (headless-tick! hl ms)    time passes: ms after the last input, the root's deadlines run
;;   (headless-resize! hl w h) (headless-root hl)
;;
;; Each input runs a frame after it, as a window's event loop would.
(require racket/contract/base "../base/geom.rkt" "../drawing/picture.rkt" "../drawing/theme.rkt" "../tree/element.rkt" "../runtime/root.rkt" (only-in "../runtime/menu-service.rkt" menu-service?) "../drawing/current-backend.rkt" "../drawing/drawing-backend.rkt"
         (only-in "../tree/signal.rkt" run-posted-signals!) (only-in "../tree/keys.rkt" key/c))
(define size/c (and/c real? (not/c negative?)))
(define damage/c (listof rect?))
;; seen: the frame's picture, or #f when it was painted since it was last read
(struct headless (root [frame #:mutable] [seen #:mutable] [frames #:mutable]))

(define mods/c (listof (or/c 'shift 'control 'alt 'meta)))
(define at/c (->* (headless? real? real?) (#:mods mods/c) damage/c))
(define pointer/c (->* (headless? real? real?) (#:mods mods/c #:device (or/c 'mouse 'touch 'pen) #:id exact-nonnegative-integer?) damage/c))
(provide
 (contract-out
  [make-headless (->* (element?) (#:width size/c #:height size/c #:scale (and/c real? positive?) #:theme (or/c #f theme/c)
                                        #:clock (or/c #f (-> real?)) #:menus (or/c #f menu-service?))
                      headless?)]
  [headless? (-> any/c boolean?)]
  [headless-root (-> headless? root?)]
  [headless-picture (-> headless? picture?)]
  [headless-frames (-> headless? exact-nonnegative-integer?)]
  [headless-frame! (-> headless? damage/c)]
  [headless-paint-all! (-> headless? void?)]
  [headless-resize! (->* (headless? size/c size/c) ((and/c real? positive?)) damage/c)]
  [headless-move! pointer/c]
  [headless-down! pointer/c]
  [headless-up! pointer/c]
  [headless-click! at/c]
  [headless-right-click! at/c]
  [headless-tick! (-> headless? real? damage/c)]
  [headless-key! (->* (headless? key/c) (#:mods (listof symbol?)) any)]))


(define (headless-picture hl)
  (or (headless-seen hl)
      (let* ([f (headless-frame hl)] [p ((drawing-backend-read-frame (frame-backend f)) f)])
        (set-headless-seen! hl p)
        p)))

(define (backing w h scale)
  (define (pixels v) (inexact->exact (ceiling (* scale (max 1 v)))))
  ((drawing-backend-make-frame (current-drawing-backend)) (pixels w) (pixels h) scale #f '()))

(define (make-headless el #:width [w 400] #:height [h 300] #:scale [scale 1] #:theme [theme #f] #:clock [clock #f] #:menus [menus #f])
  (define r (make-root el #:width w #:height h #:scale scale #:theme theme #:clock clock #:menus menus))
  (define hl (headless r (backing w h scale) #f 0))
  (headless-frame! hl)
  hl)

(define (paint! hl rects)
  (set-headless-seen! hl #f)
  (void (root-paint! (headless-root hl) (headless-frame hl) rects)))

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
  (set-headless-frame! hl (backing w h scale))
  (headless-frame! hl))

(define (pointer! hl type x y mods #:button [button 'left] #:device [device 'mouse] #:id [id 0])
  (root-pointer! (headless-root hl) type x y #:button button #:mods mods #:device device #:id id)
  (headless-frame! hl))
(define-values (headless-move! headless-down! headless-up!)
  (let ([tells (lambda (type name)
                 (procedure-rename
                  (lambda (hl x y #:mods [mods '()] #:device [device 'mouse] #:id [id 0]) (pointer! hl type x y mods #:device device #:id id))
                  name))])
    (values (tells 'pointer-move 'headless-move!) (tells 'pointer-down 'headless-down!) (tells 'pointer-up 'headless-up!))))
(define (click! hl x y mods button)
  (pointer! hl 'pointer-move x y mods) (pointer! hl 'pointer-down x y mods #:button button) (pointer! hl 'pointer-up x y mods #:button button))
(define (headless-right-click! hl x y #:mods [mods '()]) (click! hl x y mods 'right))
(define (headless-tick! hl ms)
  (root-tick! (headless-root hl) (+ (current-inexact-milliseconds) ms))
  (headless-frame! hl))
(define (headless-click! hl x y #:mods [mods '()]) (click! hl x y mods 'left))
(define (headless-key! hl key #:mods [mods '()])
  (begin0 (root-key! (headless-root hl) 'key-down key #:mods mods)
          (root-key! (headless-root hl) 'key-up key #:mods mods)
          (headless-frame! hl)))
