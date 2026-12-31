#lang racket/base
;; The headless host (design §5 and §11): a window of the driver's over the test backend (native/test-backend.rkt), a host of its own
;; for each, turned by the test. So what a test drives here is what a program's window is, but that nothing happens by itself:
;; the time is what the test says it is, and callbacks run in the test's parameters.
;;
;;   (make-headless el #:width w #:height h #:scale s #:theme t #:clock now)  -> headless
;;       now: the time in ms, for a test to set, by which transitions run; without one a change shows at once
;;   (headless-frame! hl)      one frame: style, layout, paint the damage; -> the damage painted
;;   (window-picture hl)     what the window would show, a picture (w*s x h*s pixels); also of an open window of the headless window host
;;   (headless-click! hl x y) (headless-move! hl x y) (headless-key! hl key #:mods m)
;;   (headless-right-click! hl x y)   a right-button press and release (a context menu)
;;       each of these, and headless-down! and headless-up!, takes #:mods, the keys held meanwhile: '(meta) for Command.
;;       move!, down! and up! also take #:device, 'touch for a finger, and #:id, which finger it is
;;   (headless-tick! hl ms)    time passes: ms after the last input, the root's deadlines run
;;   (headless-resize! hl w h) (headless-root hl)
;;
;; Each input runs one frame after it. A headless host is a native-window of the driver's, whose functions take it too.
(require "../base/contract.rkt" "../base/geom.rkt" "../drawing/picture.rkt" "../drawing/theme.rkt" "../tree/element.rkt" "../runtime/root.rkt"
         "../drawing/drawing-backend.rkt" (only-in "../tree/signal.rkt" run-posted-signals!) (only-in "../tree/keys.rkt" key/c)
         "native/backend.rkt" "native/driver.rkt" "native/test-backend.rkt")
(define size/c (and/c real? (not/c negative?)))
(define damage/c (listof rect?))
;; What is kept of each: its picture, once it was read, and which frame that was.
(struct offscreen ([seen #:mutable] [seen-at #:mutable]))
(define hosts (make-ephemeron-hasheq))
(define (headless? v) (and (native-window? v) (hash-has-key? hosts v)))
(define headless-root native-window-root)
(define headless-frames native-window-frames)

(define mods/c (listof (or/c 'shift 'control 'alt 'meta)))
(define at/c (->* (headless? real? real?) (#:mods mods/c) damage/c))
(define pointer/c (->* (headless? real? real?) (#:mods mods/c #:device (or/c 'mouse 'touch 'pen) #:id exact-nonnegative-integer?) damage/c))
(provide
 (contract-out
  [make-headless (->* (element?) (#:width size/c #:height size/c #:scale (and/c real? positive?) #:theme (or/c #f theme/c)
                                        #:clock (or/c #f (-> real?)))
                      headless?)]
  [headless? (-> any/c boolean?)]
  [headless-root (-> headless? root?)]
  [window-picture (-> (or/c headless? drawn-by-test-backend?) picture?)]
  [headless-frames (-> headless? exact-nonnegative-integer?)]
  [headless-frame! (-> headless? damage/c)]
  [headless-paint-all! (-> headless? void?)]
  [headless-resize! (->* (headless? size/c size/c) ((and/c real? positive?)) damage/c)]
  [headless-move! pointer/c]
  [headless-down! pointer/c]
  [headless-up! pointer/c]
  [headless-cancel! pointer/c]   ; the system takes the pointer that is down for itself
  [headless-click! at/c]
  [headless-right-click! at/c]
  [headless-tick! (-> headless? real? damage/c)]
  [headless-key! (->* (headless? key/c) (#:mods (listof symbol?)) any)]))


(define (points v) (max 1 v))
;; A display with room for a window of any size, whose own bars and docks take nothing.
(define (room scale) (host-screen 0 0 100000 100000 scale (rect 0 0 100000 100000)))

(define (make-headless el #:width [w 400] #:height [h 300] #:scale [scale 1] #:theme [theme #f] #:clock [clock #f])
  (define-values (b _control) (make-test-backend #:scale scale #:screens (list (room scale)) #:accessibility? #f #:services '()))
  (define hl (open-native-window b el #:width (points w) #:height (points h) #:theme theme #:clock clock #:by-hand? #t))
  (hash-set! hosts hl (offscreen #f #f))
  (headless-frame! hl)
  hl)

(define (window-picture hl)
  (define (seen-now)
    (define f (native-window-frame hl))
    ((drawing-backend-read-frame (frame-backend f)) f))
  (define o (hash-ref hosts hl #f))
  (cond
    [(not o)               ; a window: what changed since its last frame is drawn first
     (headless-frame! hl)
     (seen-now)]
    [else
     (unless (eqv? (offscreen-seen-at o) (headless-frames hl))
       (set-offscreen-seen! o (seen-now))
       (set-offscreen-seen-at! o (headless-frames hl)))
     (offscreen-seen o)]))
;; An open window of a program that runs with RALLY_HOST=headless: its frames can be read, as those of a desktop's window can't.
(define (drawn-by-test-backend? v)
  (and (native-window? v) (not (native-window-closed? v)) (test-backend? (native-window-backend v))))

(define (headless-frame! hl)
  (run-posted-signals!)   ; what other threads posted, as a host's loop sets it before a frame
  (native-window-request-frame! hl)
  (native-host-step! (native-window-backend hl) #:timeout 0)
  (define damage (native-window-damage hl))
  ;; a frame with nothing to paint is not painted, but a check of what painters draw (current-replay-check) looks at it too
  (when (null? damage) (void (root-paint! (headless-root hl) (native-window-frame hl) '())))
  damage)
(define (headless-paint-all! hl)
  (define r (headless-root hl))
  (root-frame! r)
  (void (root-paint! r (native-window-frame hl) (list (rect 0 0 (root-width r) (root-height r)))))
  (set-offscreen-seen-at! (hash-ref hosts hl) #f))

(define (headless-resize! hl w h [scale (root-scale (headless-root hl))])
  ((test-backend-control (native-window-backend hl)) 'resize! (native-window-handle hl) (points w) (points h) scale)
  (headless-frame! hl))

(define (pointer! hl type x y mods #:button [button 'left] #:device [device 'mouse] #:id [id 0])
  (native-window-hear! hl (make-host-pointer (native-window-handle hl) type x y #:button button #:mods mods #:device device #:id id))
  (headless-frame! hl))
(define-values (headless-move! headless-down! headless-up! headless-cancel!)
  (let ([tells (lambda (type name)
                 (procedure-rename
                  (lambda (hl x y #:mods [mods '()] #:device [device 'mouse] #:id [id 0]) (pointer! hl type x y mods #:device device #:id id))
                  name))])
    (values (tells 'pointer-move 'headless-move!) (tells 'pointer-down 'headless-down!) (tells 'pointer-up 'headless-up!)
            (tells 'pointer-cancel 'headless-cancel!))))
(define (click! hl x y mods button)
  (pointer! hl 'pointer-move x y mods) (pointer! hl 'pointer-down x y mods #:button button) (pointer! hl 'pointer-up x y mods #:button button))
(define (headless-right-click! hl x y #:mods [mods '()]) (click! hl x y mods 'right))
(define (headless-tick! hl ms)
  (root-tick! (headless-root hl) (+ (current-inexact-milliseconds) ms))
  (headless-frame! hl))
(define (headless-click! hl x y #:mods [mods '()]) (click! hl x y mods 'left))
(define (headless-key! hl key #:mods [mods '()])
  (define (hear! type) (native-window-hear! hl (host-key (native-window-handle hl) type key mods #f)))
  (begin0 (hear! 'key-down)
          (hear! 'key-up)
          (headless-frame! hl)))
