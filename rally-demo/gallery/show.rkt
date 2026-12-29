#lang racket/base
;; The gallery's page of a show: pictures one after another, over which the pointer hides when it rests, while the display is kept on.
(require racket/contract/base
         "page.rkt" "../../rally/main.rkt" "../../rally/element.rkt" "../../rally/draw.rkt" "../../rally/system.rkt"
         (only-in "../../rally/test.rkt" headless-kept-awake headless-move! headless-frame! headless-root root-cursor root-pointer!))
(provide (contract-out [show-pages (listof page?)]))

(define rest-ms 1200)      ; how long the pointer rests before it hides
(define current-wait (make-parameter call-after))      ; the checks run with no loop that a wait could end in
(define slides '("Dawn" "Noon" "Dusk"))
(define skies (hash "Dawn" (cons (rgba 74 62 112) (rgba 244 164 120)) "Noon" (cons (rgba 60 128 200) (rgba 190 224 244)) "Dusk" (cons (rgba 24 26 58) (rgba 170 72 88))))
(define reason "Showing the gallery's slides")

(define (draw-slide! g w h name)
  (define sky (hash-ref skies name))
  (fill-rect! g (linear-gradient (list (cons 0 (car sky)) (cons 1 (cdr sky)))) 0 0 w h)
  (define r (* 0.12 h))
  (define up (hash-ref (hash "Dawn" 0.68 "Noon" 0.24 "Dusk" 0.74) name))
  (fill-rounded-rect! g (rgba 255 240 204) (- (* 0.62 w) r) (- (* up h) r) (* 2 r) (* 2 r) r)
  ;; the ground in front of it
  (fill-rect! g (rgba 28 36 48) 0 (* 0.84 h) w (- h (* 0.84 h))))

(define (show-view)
  (define at (signal 0))
  (define resting? (signal #f))
  (define awake (signal #f))
  (define stop! void)
  (define last-place #f)
  ;; each move shows the pointer and starts the wait again
  (define (moved! e)
    (when (pointer-event? e)
      (case (event-type e)
        [(pointer-move)
         (define place (cons (event-x e) (event-y e)))
         (unless (equal? place last-place)
           (set! last-place place)
           (stop!)
           (signal-set! resting? #f)
           (set! stop! ((current-wait) rest-ms (lambda () (signal-set! resting? #t)))))]
        [(pointer-down) (signal-update! at (lambda (n) (modulo (add1 n) (length slides))))])))
  (define (stay-awake! on?)
    (let-sleep! (signal-peek awake))
    (signal-set! awake (and on? (keep-awake! #:reason reason))))
  (while-attached!
   (column #:gap 12 #:padding 4 #:grow 1
           (canvas #:key 'slide #:name "Slide" #:grow 1 (signal-map (lambda (n) (lambda (g w h _look) (draw-slide! g w h (list-ref slides n)))) at)
                   #:cursor (signal-map (lambda (r) (if r 'none 'default)) resting?)
                   #:on-pointer moved!)
           (row #:gap 16 #:align 'center
                (text (signal-map (lambda (n) (format "~a, ~a of ~a" (list-ref slides n) (add1 n) (length slides))) at) #:key 'which)
                (switch "Keep the display on" #:key 'awake #:checked? (signal-map (lambda (a) (and a #t)) awake) #:on-change stay-awake!)))
   (lambda () (lambda () (stop!) (stay-awake! #f)))))

(define show-page
  (page 'show "A show" #:icon 'image
        #:about "Click for the next picture. The pointer hides over it when it rests, and comes back when it moves. The switch keeps the display from going dark meanwhile."
        #:view show-view
        #:exercise (exercise "Move the pointer over the picture"
                             (lambda (el r)
                               (define-values (x y) (middle (part el 'slide)))
                               (lambda (i) (root-pointer! r 'pointer-move (+ x (modulo i 40)) y))))
        #:checks
        (list
         (check "a pointer at rest hides over the picture, and a move brings it back"
                (lambda (hl el)
                  (define r (headless-root hl))
                  (define-values (x y) (middle (part el 'slide)))
                  (define ended void)
                  (parameterize ([current-wait (lambda (_ms thunk) (set! ended thunk) (lambda () (set! ended void)))])
                    (define (move! x) (headless-move! hl x y) (headless-frame! hl) (root-cursor r))
                    (expect "it moved" (move! x) 'default)
                    (ended)
                    (headless-frame! hl)
                    (expect "it rested" (root-cursor r) 'none)
                    (expect "it moved again" (move! (add1 x)) 'default))))
         (check "a click shows the next picture"
                (lambda (hl el)
                  (click! hl (part el 'slide))
                  (expect "the second" (said el 'which) "Noon, 2 of 3")))
         (check "the display is kept on while the switch says so"
                (lambda (hl el)
                  (define (held?) (and (member (list reason 'display) (headless-kept-awake)) #t))
                  (expect "at first" (held?) #f)
                  (click! hl (part el 'awake))
                  (expect "switched on" (held?) (host-offers? 'keep-awake))      ; a desktop may have no way to do it
                  (click! hl (part el 'awake))
                  (expect "switched off" (held?) #f))))))

(define show-pages (list show-page))
