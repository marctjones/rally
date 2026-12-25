#lang racket/base
;; What moves the list: the wheel, the keys and its scroll bar (rally #312).
(require racket/math "../../base/geom.rkt" "../../tree/element.rkt" "../../runtime/element-services.rkt" "../../runtime/moving.rkt"
         "../../mechanisms/item-source.rkt" "../../base/row-scroll.rkt" "../../paint-kit/scroll-bar.rkt" "../../paint-kit/base.rkt" "state.rkt"
         "kind.rkt" "rows.rkt" "geometry.rkt")
(provide move! glide! glide-on! moved seen bar-of on-bar? paint-bar scroll-to-index! list-view-scroll-to! row-under)

;; Moves the list: (cons 'by pixels); (list 'show i key), as little as shows the whole of the row that is i now; or
;; (cons 'at f), f of the way from the start to the end. What a wheel has still to go is let go of.
(define (move! el m)
  (set-list-state-glide! (state el) #f)
  (cond
    [(measured? el) (void)]
    [(content-height? el)
     ;; one that says where to be, whatever came before, leaves nothing of that to do
     (define st (state el))
     (set-list-state-moves! st (if (eq? (car m) 'at) (list m) (append (list-state-moves st) (list m))))
     (invalidate! el (shown-changed el))]
    [else
     (define-values (top shift) (place el))
     (define-values (t s) (moved el m top shift (height-of el) (rows-room el)))
     (keep-place! el t s)
     (unless (and (= t top) (= (exact-round s) (exact-round shift))) (invalidate! el (shown-changed el)))]))
;; A notch of a wheel is gone over a while: The state's glide is the pixels asked for since the list last stood still and
;; those it has moved by. Each frame's layout moves it on (glide-on!). A notch the other way turns from where the list is.
(define (glide! el by)
  (define st (state el))
  (define now (list-state-glide st))
  (define gone (if now (cdr now) 0))
  (define left (if now (- (car now) gone) 0))
  (define left* (if (negative? (* left by)) 0 left))
  (when (zero? left*) (motion-value! el 'scroll gone))
  (set-list-state-glide! st (cons (+ gone left* by) gone))
  (invalidate! el '(arrange)))
(define (glide-on! el)
  (define st (state el))
  (define now (list-state-glide st))
  (when (and now (element-frame-time el))
    (define to (car now))
    (define at (motion-value el 'scroll to #:affects '(arrange)))
    (define by (- at (cdr now)))
    (if (= at to) (set-list-state-glide! st #f) (set-list-state-glide! st (cons to at)))
    (unless (zero? by)
      (cond
        [(content-height? el) (set-list-state-moves! st (append (list-state-moves st) (list (cons 'by by))))]
        [else
         (define-values (top shift) (place el))
         (define-values (t s) (moved el (cons 'by by) top shift (height-of el) (rows-room el)))
         (keep-place! el t s)
         ;; other rows came under the pointer
         (define pointer (list-state-pointer st))
         (when (and pointer (list-state-hover st)) (set-list-state-hover! st (row-under el (car pointer) (cdr pointer))))])
      (invalidate! el '(paint accessibility)))))
;; Where a move from a place leads.
(define (moved el m top shift height room)
  (define rs (list-view-rows el))
  (define n (rows-count rs))
  (case (car m)
    [(by) (settle top (+ shift (cdr m)) n height room)]
    [(at) (settle-at (cdr m) n height room)]
    [else
     (define i (cadr m)) (define key (caddr m))
     (define now (if (and (< i n) (equal? (source-row-key (rows-ref rs i)) key)) i (rows-index rs key)))
     (define-values (t s) (settle top shift n height room))
     (if now (settle-to-show now t s n height room) (values t s))]))

;;
;; Down the end edge, below the headings, when not every row is in view. It is drawn in the margin that a row's text
;; keeps from the edge, so it takes no room from the rows, and none are laid out again when it comes and goes. It counts
;; rows (rows-seen), so it needs the height of none but those in view.
(define bar-width 8)
(define (bar-track el) (max 0 (- (rect-h (element-bounds el)) (header-h el))))
(define (seen el)
  (cond
    [(measured? el) #f]
    [else
     (define-values (top shift) (place el))
     (rows-seen top (exact-round shift) (n-rows el) (height-of el) (bar-track el))]))
(define (bar-of el)
  (scroll-bar 'vertical
              (lambda () (bar-track el))
              (lambda ()
                (define s (seen el))
                (and s (scroll-thumb (bar-track el) (cdr s) (n-rows el) (or (scroll-bar-dragged el) (car s)))))
              (lambda (f) (move! el (cons 'at f)))
              ;; a page keeps a row of what was in view
              (lambda (way)
                (define s (seen el))
                (when (and s (not (= (car s) (if (< way 0) 0 1))))
                  (move! el (cons 'by (* way (max (row-h el) (- (bar-track el) (row-h el))))))
                  (when (content-height? el) 'later)))))
(define (on-bar? el x y)
  (and (>= y (header-h el))
       (if (eq? (property el 'direction) 'rtl) (< x scroll-bar-reach) (>= x (- (rect-w (element-bounds el)) scroll-bar-reach)))
       (seen el)
       #t))
(define (paint-bar el g w)
  (define at ((scroll-bar-place (bar-of el))))
  (when at
    (draw-scroll-thumb! g el (if (eq? (property el 'direction) 'rtl) 2 (- w bar-width -2)) (+ (header-h el) (car at) 2) 4 (- (cdr at) 4)
                        (look-ref (element-look el) 'foreground))))
(define (scroll-to-index! el i) (move! el (list 'show i (key-at el i))))
(define (list-view-scroll-to! el key)
  (define i (rows-index (list-view-rows el) key))
  (when i (scroll-to-index! el i)))

;; The row that the pointer is on, for its look: none when it is on the scroll bar.
(define (row-under el x y) (and (not (on-bar? el x y)) (row-at el x y)))
