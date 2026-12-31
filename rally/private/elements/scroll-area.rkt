#lang racket/base
;; A scroll view as a Rally element (layer 4; design §6's scroll panel): one child, shown through a view
;; that clips it. The child is laid out at the view's width and its own height, and scrolls up and down
;; by being placed again, without a layout, while the view and the content stay as they are;
;; with #:scroll 'both it is laid out at its own width where that is more, and scrolls sideways too. The
;; wheel scrolls, Page Up, Page Down, Home and End do when nothing inside takes them, and the focus moving
;; to an element out of sight scrolls it into view.
;;
;; The bars are strips of the area's own, down the right (the left under direction 'rtl) and along the bottom,
;; there when the content does
;; not fit; the view is what is left, and is what the content is clipped to (element-clip-rect), so that
;; content scrolled sideways stops at the bars and a press on a bar is the area's.
;; A thumb is dragged, and a press beside it goes a view at a time, and on while it is held
;; (paint-kit/scroll-bar.rkt, shared with the text view and the data grid).
;;
;; Under a theme with 'springy-scrolling? fingers on a trackpad pull the content past its end, and it springs back
;; (paint-kit/overscroll.rkt). The offset stays at the end meanwhile.
;;
;; Right to left, a view that scrolls sideways starts at the content's right end, and offset-x counts from there.
;;
;;   (scroll-area #:grow 1 content)    (scroll-area #:scroll 'both content)
;;   (scroll-area-offset el)  (scroll-area-offset-x el)  (scroll-area-scroll-to! el y [x])
(require "../base/contract.rkt" racket/math racket/list "../base/geom.rkt" "../drawing/gfx.rkt" "../tree/element.rkt" (only-in "../tree/semantics.rkt" semantics) "../mechanisms/layout.rkt"
         "../runtime/element-services.rkt" "../mechanisms/input.rkt" (only-in "../mechanisms/accessibility.rkt" vnode) "../paint-kit/base.rkt" "../paint-kit/scroll-bar.rkt" "../paint-kit/overscroll.rkt" (only-in "../mechanisms/revealing.rkt" reveal-by))
(provide scroll-area scroll-area-type scroll-area-style-names
         (contract-out
          [scroll-area? (-> any/c boolean?)]
          [scroll-area-offset (-> scroll-area? real?)]
          [scroll-area-offset-x (-> scroll-area? real?)]
          [scroll-area-scroll-to! (->* (scroll-area? real?) ((or/c #f real?)) boolean?)]))

(define gutter 10)

(define (data el) (element-data el))
(define (offset el) (hash-ref (data el) 'offset 0))
(define (offset-x el) (hash-ref (data el) 'offset-x 0))
(define (scroll-area-offset el) (offset el))
(define (scroll-area-offset-x el) (offset-x el))
(define (content el) (let ([cs (element-children el)]) (and (pair? cs) (car cs))))
(define (content-size el) (let ([c (content el)]) (if c (element-size c) (size 0 0))))
(define (view-w el) (rect-w (element-clip-rect el)))
(define (view-h el) (rect-h (element-clip-rect el)))
(define (max-offset el) (max 0 (- (size-h (content-size el)) (view-h el))))
(define (max-offset-x el) (max 0 (- (size-w (content-size el)) (view-w el))))
(define (both? el) (eq? (property el 'scroll) 'both))
(define (rtl? el) (eq? (property el 'direction) 'rtl))
;; How far x is along the bar at the bottom from its start, and which way offset-x goes as x grows.
(define (along el x)
  (define view (element-clip-rect el))
  (if (rtl? el) (- (rect-right view) x) (- x (rect-x view))))
(define (onward el dx) (if (rtl? el) (- dx) dx))

;; Places the content at the offsets now held, with the overscroll the last layout showed.
;; The view and the content size stay what that layout made them.
(define (place-content! el)
  (define kid (content el))
  (when kid
    (define s (element-size kid))
    (define vw (view-w el))
    (define vh (view-h el))
    (define down (hash-ref (data el) 'bar? #f))
    (define across (hash-ref (data el) 'bar-x? #f))
    (define over (hash-ref (data el) 'over 0))
    (define over-x (hash-ref (data el) 'over-x 0))
    (define off (offset el))
    (define off-x (offset-x el))
    (define left (if (and down (rtl? el)) gutter 0))
    (define x (+ off-x over-x))
    (place-child! kid (if (rtl? el) (+ left (round (- vw (size-w s))) x) (- x)) (- (+ off over)))
    (hash-set! (data el) 'bars
               (list (and down (list vh (size-h s) off over))
                     (and across (list vw (size-w s) off-x over-x))))))

;; Scrolls to y, and to x where one is given; -> whether anything moved.
;; A scroll that leaves the view and the content as they are places the content and does not lay it out again.
(define (scroll-area-scroll-to! el y [x #f])
  ;; whole, as a layout has them: what is most need not be
  (define (held-to at most) (exact-round (max 0 (min at most))))
  (define y* (held-to y (max-offset el)))
  (define x* (if x (held-to x (max-offset-x el)) (offset-x el)))
  (cond
    [(and (= y* (offset el)) (= x* (offset-x el))) #f]
    [else
     (hash-set! (data el) 'offset y*)
     (hash-set! (data el) 'offset-x x*)
     (cond
       [(and (content el) (not (flag? el 'measure)) (pair? (hash-ref (data el) 'bars #f)))
        (place-content! el)
        (invalidate! el '(paint accessibility))]
       [else (invalidate! el '(measure paint accessibility))])
     #t]))

(define (scroll-layout el c)
  (define kid (content el))
  (define w (constraints-max-w c)) (define h (constraints-max-h c))
  (define wide? (both? el))
  (cond
    [(not kid) (constraints-clamp c (size 0 0))]
    [else
     ;; The content is laid out in the whole area first, and again in what a bar leaves where it turns out
     ;; to need one; a bar along the bottom may in turn call for the one down the side.
     ;; With a bar there before, there most likely is one again: then whether it is needed is only asked, so that
     ;; what did not change in the content stays laid out for the width it has.
     (define (lay! down? [layout! layout-child!])
       (define vw (max 0 (- w (if down? gutter 0))))
       ;; the view's width; where the area scrolls sideways, the content's own width if that is more.
       ;; Always a width, never "as wide as you like": content that stretches would have no end.
       (define cw (if wide? (max vw (or (min-content-width kid) (size-w (intrinsic-size kid)))) vw))
       (layout! kid (constraints cw cw 0 +inf.0)))
     (define (too-tall? s across?) (and (< h +inf.0) (> (size-h s) (- h (if across? gutter 0)))))
     (define (too-wide? s down?) (and wide? (> (size-w s) (- w (if down? gutter 0)))))
     (define asked (and (hash-ref (data el) 'bar? #f) (lay! #f size-under)))
     (define s0 (if (and asked (too-tall? asked #f)) asked (lay! #f)))
     (define down0 (too-tall? s0 #f))
     (define s1 (if down0 (lay! #t) s0))
     (define across (too-wide? s1 down0))
     (define down (or down0 (and across (too-tall? s1 #t))))
     (define s (if (eq? down down0) s1 (lay! down)))
     (define outer (constraints-clamp c (size w (if (< h +inf.0) h (+ (size-h s) (if across gutter 0))))))
     (hash-set! (data el) 'bar? down)
     (hash-set! (data el) 'bar-x? across)
     (define vw (max 0 (- (size-w outer) (if down gutter 0)))) (define vh (max 0 (- (size-h outer) (if across gutter 0))))
     (define left (if (and down (rtl? el)) gutter 0))
     (set-element-clip-rect! el (rect left 0 vw vh))
     (define (held-to at most) (exact-round (max 0 (min at most))))
     (define off (held-to (offset el) (- (size-h s) vh)))
     (define off-x (held-to (offset-x el) (- (size-w s) vw)))
     (hash-set! (data el) 'offset off)
     (hash-set! (data el) 'offset-x off-x)
     (define over (exact-round (overscroll-shown! el 'pull vh)))
     (define over-x (exact-round (overscroll-shown! el 'pull-x vw)))
     ;; content that grew in place moves the thumbs, which are the area's own to paint
     (define bars (list (and down (list vh (size-h s) off over)) (and across (list vw (size-w s) off-x over-x))))
     (unless (equal? bars (hash-ref (data el) 'bars bars)) (invalidate! el '(paint)))
     (hash-set! (data el) 'bars bars)
     (hash-set! (data el) 'over over)
     (hash-set! (data el) 'over-x over-x)
     (define x (+ off-x over-x))
     (place-child! kid (if (rtl? el) (+ left (round (- vw (size-w s))) x) (- x)) (- (+ off over)))
     outer]))

;; The area's bars, for paint-kit/scroll-bar.rkt. While a thumb is held it is where the pointer has it, not
;; where the offset, a whole number of pixels, would put it. Past an end it is shorter, by as much as shows there.
(define (thumb-of el view content over dragged offset most)
  (scroll-thumb view view (+ content (abs (hash-ref (data el) over 0))) (or dragged (/ offset (max 1 most)))))
(define (page-of view) (max wheel-step (- view (* 2 wheel-step))))
(define (bar-down el)
  (scroll-bar 'vertical (lambda () (view-h el))
              (lambda ()
                (and (hash-ref (data el) 'bar? #f)
                     (thumb-of el (view-h el) (size-h (content-size el)) 'over
                               (scroll-bar-dragged el 'vertical) (offset el) (max-offset el))))
              (lambda (fraction) (scroll-area-scroll-to! el (* fraction (max-offset el))))
              (lambda (way) (scroll-area-scroll-to! el (+ (offset el) (* way (page-of (view-h el))))))))
(define (bar-across el)
  (scroll-bar 'horizontal (lambda () (view-w el))
              (lambda ()
                (and (hash-ref (data el) 'bar-x? #f)
                     (thumb-of el (view-w el) (size-w (content-size el)) 'over-x
                               (scroll-bar-dragged el 'horizontal) (offset-x el) (max-offset-x el))))
              (lambda (fraction) (scroll-area-scroll-to! el (offset el) (* fraction (max-offset-x el))))
              (lambda (way) (scroll-area-scroll-to! el (offset el) (+ (offset-x el) (* way (page-of (view-w el))))))))

;; An area with less room than its bar shows only what fits of it: nothing outside its box is painted again with it.
(define (scroll-paint el g w h)
  (if (< (min w h) gutter)
      (call-with-clip g 0 0 w h (lambda () (draw-bars! el g w h)))
      (draw-bars! el g w h)))
(define (draw-bars! el g w h)
  (define look (element-look el))
  (define ink (or (look-ref look 'border) (look-ref look 'foreground)))
  (define down ((scroll-bar-place (bar-down el))))
  (when down (draw-scroll-thumb! g el (if (rtl? el) 3 (- w gutter -3)) (+ (car down) scroll-thumb-inset) 4 (- (cdr down) (* 2 scroll-thumb-inset)) ink))
  (define across ((scroll-bar-place (bar-across el))))
  (define view (element-clip-rect el))
  (when across
    (define x (if (rtl? el) (- (rect-right view) (car across) (cdr across)) (+ (rect-x view) (car across))))
    (draw-scroll-thumb! g el (+ x scroll-thumb-inset) (- h gutter -3) (- (cdr across) (* 2 scroll-thumb-inset)) 4 ink)))

;; Page Up, Page Down, Home and End, when nothing inside took the key: -> whether the content moved, so
;; that at its end the key goes on to an area outside this one.
(define (on-key el e)
  (and (null? (event-mods e))
       (case (key-event-key e)
         [(page-down) (scroll-area-scroll-to! el (+ (offset el) (page-of (view-h el))))]
         [(page-up) (scroll-area-scroll-to! el (- (offset el) (page-of (view-h el))))]
         [(home) (scroll-area-scroll-to! el 0)]
         [(end) (scroll-area-scroll-to! el (max-offset el))]
         [else #f])))

;; An area that shows all it has lets the wheel go on to what is around it (#505). One that is at its end keeps it, so that a scroll which
;; reaches the end moves nothing else.
;;
;; The wheel moves an offset, from where it is, by pixels: -> how many of those were past the end. An offset is a whole
;; number of pixels, and what is left of one is kept for the next event, since a trackpad moved slowly asks for less than
;; a pixel at a time.
(define (wheel-by! el key from by most go!)
  (define to (+ from (hash-ref (data el) key 0) by))
  (define held (max 0 (min to most)))
  (define whole (exact-round held))
  (hash-set! (data el) key (- held whole))
  (go! whole)
  (- to held))
(define (on-wheel el e)
  (define dy (* wheel-step (wheel-event-dy e)))
  (define dx (onward el (* wheel-step (wheel-event-dx e))))
  (define springy? (overscroll-on? el))
  ;; fingers never go quite straight: only the way they mostly go is pulled past an end
  (overscroll-wheel! el 'pull dy (view-h el) e #:springy? (and springy? (hash-ref (data el) 'bar? #f) (>= (abs dy) (abs dx)))
                     (lambda (by) (wheel-by! el 'rest (offset el) by (max-offset el) (lambda (y) (scroll-area-scroll-to! el y)))))
  (when (both? el)
    (overscroll-wheel! el 'pull-x dx (view-w el) e #:springy? (and springy? (hash-ref (data el) 'bar-x? #f) (> (abs dx) (abs dy)))
                       (lambda (by) (wheel-by! el 'rest-x (offset-x el) by (max-offset-x el) (lambda (x) (scroll-area-scroll-to! el (offset el) x)))))))

;; Scrolls by so many pixels, the way they lie on the screen.
(define (by! el dx dy)
  (scroll-area-scroll-to! el (+ (offset el) dy) (and (both? el) (+ (offset-x el) (onward el dx)))))
(define (reveal! el r) (reveal-by (element-clip-rect el) r (lambda (dx dy) (by! el dx dy))))
(define (scrolls el)
  (define-values (down across) (values (max-offset el) (if (both? el) (max-offset-x el) 0)))
  (bars-scrolling (element-clip-rect el) (lambda (dx dy) (by! el dx dy)) #:mirrored? (rtl? el)
                  #:down (bar-down el) #:y (offset el) #:y-max down #:across (bar-across el) #:x (offset-x el) #:x-max across))

(define (on-event el e)
  (case (event-type e)
    [(wheel) (on-wheel el e) (or (positive? (max-offset el)) (and (both? el) (positive? (max-offset-x el))))]
    [(key-down) (on-key el e)]
    ;; a press on a bar: the strips are the area's own, the view is laid out beside them. The corner
    ;; between two bars is no one's.
    [(pointer-down)
     (define x (event-x e)) (define y (event-y e))
     (define on-down? (and (hash-ref (data el) 'bar? #f) (if (rtl? el) (< x (rect-x (element-clip-rect el))) (>= x (view-w el)))))
     (define on-across? (and (hash-ref (data el) 'bar-x? #f) (>= y (view-h el))))
     (cond [(not (eq? (pointer-event-button e) 'left)) #f]
           [(and on-down? on-across?) #t]
           [on-down? (scroll-bar-press! el (bar-down el) y) #t]
           [on-across? (scroll-bar-press! el (bar-across el) (along el x)) #t]
           [else #f])]
    [(pointer-move)
     (and (has-state? el 'pressed)
          (or (scroll-bar-move! el (bar-down el) (event-y e)) (scroll-bar-move! el (bar-across el) (along el (event-x e)))))]
    [(pointer-up) (when (scroll-bar-release! el) (invalidate! el '(paint))) #f]
    [(focus)
     ;; the focused element: reveal it (the event bubbles here from it, and to the areas around this one)
     (define r (element-root-of el))
     (define f (and r (root-focused r)))
     (when (and f (memq el (element-ancestors f)))
       (define-values (in at) (values (element-absolute-bounds f) (element-absolute-bounds el)))
       (reveal! el (rect-translate in (- (rect-x at)) (- (rect-y at)))))
     #f]
    [else #f]))

;; The bars there are, for assistive technology: how far along each view is, in percent.
(define (bar-nodes el)
  (define view (element-clip-rect el))
  (define (percent at most) (exact-round (* 100 (/ at (max 1 most)))))
  (define (bar axis value bounds)
    (define (go! percent)
      (when (real? percent) ((scroll-bar-to-fraction! (if (eq? axis 'vertical) (bar-down el) (bar-across el))) (max 0 (min 1 (/ percent 100))))))
    (vnode axis 'scroll-bar #f #:value value #:min 0 #:max 100 #:states (list axis) #:bounds bounds #:actions (hasheq 'set-value go!)))
  (append
   (if (hash-ref (data el) 'bar? #f)
       (list (bar 'vertical (percent (offset el) (max-offset el))
                  (rect (if (rtl? el) 0 (rect-right view)) 0 gutter (rect-h view))))
       '())
   (if (hash-ref (data el) 'bar-x? #f)
       (list (bar 'horizontal (percent (offset-x el) (max-offset-x el))
                  (rect (rect-x view) (rect-bottom view) (rect-w view) gutter)))
       '())))

(define-element scroll-area
  #:style-names (#:parts (scroll-bar))
  #:keeps '(offset offset-x)
  #:properties (append look-properties (properties [clip-children? #t paint]
                                                   [scroll 'vertical measure paint #:contract (or/c 'vertical 'both)]))
  #:intrinsic (lambda (el) (let ([k (content el)]) (if k (size (+ (size-w (intrinsic-size k)) gutter) 60) (size 0 0))))
  #:layout scroll-layout
  #:paint scroll-paint
  #:on-event on-event
  #:pans (lambda (el)
           (append (if (positive? (max-offset el)) '(y) '())
                   (if (and (eq? (property el 'scroll) 'both) (positive? (max-offset-x el))) '(x) '())))
  #:scrolls scrolls
  #:rows bar-nodes
  #:role 'scroll-area
  #:semantics (lambda (el) (semantics #:role 'scroll-area)))
