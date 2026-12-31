#lang racket/base
;; split-view (layer 4; primitive; docs/DESIGN.md §11, rally #1017): any number of panes beside or above each other, with a divider
;; between each two that the pointer drags and the keyboard moves.
;;
;;   (split-view #:value sizes #:on-change (lambda (sizes) (signal-set! ...))
;;               (split-item sidebar #:id 'side #:size 220 #:min 140 #:max 400 #:collapsible? #t)
;;               (split-item editor #:id 'editor)                          the size left out is (fr 1), a share of what is left
;;               (split-item preview #:id 'preview #:size (fr 1) #:min 200))
;;
;; #:value is a hash from a pane's id to its size, points or (fr n); a pane it does not name has its #:size. Given a signal, the
;; split view shows that and reports what a person does through #:on-change, with every pane's size, so a program can store the
;; hash and give it back; given a plain hash, or none, it keeps its own. A pane that is no split-item has its place, 0 for the first,
;; as its id. One that is not visible takes no room and has no divider. How panes share the room, and what a divider takes from which,
;; is mechanisms/split-sizes.rkt's.
;;
;; A #:collapsible? pane collapses when it is dragged below half its minimum, and by Return on its divider, which stays to bring it
;; back, at the size it had. #:collapsed? of the item, a value or a signal, says whether it is; #:on-collapse gets (id collapsed?).
;;
;; A double click on a divider gives the pane before it, or else the one after, the #:size it was declared with in points; where neither
;; has one, both the same room (#514). A divider is a stop in the Tab order: the arrows move it by 16 points, with Shift by 1, Home and End
;; to its limits. For assistive technology it is a 'splitter whose value is the points of the pane before it.
;; Element styles: 'split-divider: 'background is the line, the 'hover and 'pressed states change it, padding-x is how far to each side
;; of the line a press still takes it.
(require "../base/contract.rkt" racket/list racket/string "../base/geom.rkt" "../drawing/gfx.rkt" "../tree/element.rkt" "../tree/semantics.rkt"
         "../mechanisms/layout.rkt" "../mechanisms/split-sizes.rkt" "../runtime/element-services.rkt" "../mechanisms/input.rkt" "../paint-kit/base.rkt")
(provide split-view split-view-type split-item split-item-type
         (contract-out
          [split-view? (-> any/c boolean?)]
          [split-item? (-> any/c boolean?)]
          [split-view-value (-> split-view? (and/c hash? immutable?))]
          [split-view-points (-> split-view? any/c exact-nonnegative-integer?)]
          [split-view-dividers (-> split-view? (listof element?))]
          [split-view-focus-divider! (-> split-view? any)]
          [draw-split-divider! (->* (gfx? rect? (and/c hash? immutable?)) (#:focused? any/c #:horizontal? any/c #:ring (and/c hash? immutable?)) any)]))

(define-element split-item
  #:child-boundaries? #t
  #:properties (properties [id #f measure accessibility]
                           [size (fr 1) measure #:contract pane-size/c]
                           [min 60 measure #:contract (>=/c 0)] [max +inf.0 measure #:contract (>=/c 0)]
                           [collapsible? #f measure accessibility #:contract boolean?]
                           [collapsed? #f measure accessibility #:contract boolean?])
  #:intrinsic (lambda (i) (for/fold ([s (size 0 0)]) ([k (in-list (element-children i))])
                            (define z (intrinsic-size k))
                            (size (max (size-w s) (size-w z)) (max (size-h s) (size-h z)))))
  #:layout (lambda (i c)
             (define-values (w h) (values (constraints-max-w c) (constraints-max-h c)))
             (for ([k (in-list (element-children i))])
               (layout-child! k c)
               (place-child! k 0 0))
             (if (or (infinite? w) (infinite? h)) (intrinsic-size i) (size w h)))
  #:role 'group)
(define (infinite? n) (= n +inf.0))

;; ---- what the split view has ------------------------------------------------------------------------------

(define (data s k [default #f]) (hash-ref (element-data s) k default))
(define (data! s k v) (hash-set! (element-data s) k v))
(define (across? s) (eq? (property s 'orientation) 'horizontal))
(define (rtl? s) (and (across? s) (eq? (property s 'direction) 'rtl)))

;; One pane as it is now: its element, and what split-sizes.rkt asks of it. `panes`, given by what is made of a split view
;; (split-pane.rkt), says that in the place of split-items.
(struct part (element pane declared))
(define (all-parts s)
  (define given (property s 'panes))
  (define value (property s 'value))
  (for/list ([k (in-list (filter (lambda (k) (not (split-divider? k))) (element-children s)))] [i (in-naturals)])
    (define declared
      (cond [(and given (< i (length given))) (list-ref given i)]
            [(split-item? k)
             (define low (property k 'min))
             (pane (or (property k 'id) i) (property k 'size) low (max low (property k 'max)) (property k 'collapsible?)
                   (and (property k 'collapsible?) (property k 'collapsed?)))]
            [else (pane i (fr 1) 0 +inf.0 #f #f)]))
    (part k (struct-copy pane declared [size (hash-ref value (pane-id declared) (pane-size declared))]) (pane-size declared))))
(define (shown-parts s) (filter (lambda (p) (element-visible? (part-element p))) (all-parts s)))
(define (part-id p) (pane-id (part-pane p)))

(define (grip s) (add1 (* 2 (data s 'reach 3))))      ; the line, and as much on each side
(define (extent s) (let ([b (element-bounds s)]) (if (across? s) (rect-w b) (rect-h b))))
(define (room-for s parts len) (max 0 (- len (* (grip s) (max 0 (sub1 (length parts)))))))
(define (points-of s [parts (shown-parts s)]) (share-room (map part-pane parts) (room-for s parts (extent s))))

(define (split-view-value s) (for/hash ([p (in-list (all-parts s))]) (values (part-id p) (pane-size (part-pane p)))))
(define (split-view-points s id)
  (define parts (shown-parts s))
  (or (for/first ([p (in-list parts)] [n (in-list (points-of s parts))] #:when (equal? (part-id p) id)) n) 0))
(define (split-view-dividers s) (filter split-divider? (element-children s)))
(define (split-view-focus-divider! s)
  (define ds (split-view-dividers s)) (define r (element-root-of s))
  (and r (pair? ds) (root-focus! r (car ds))))

;; The panes shown get these points, at once and as one report each: first who collapsed or opened, then the sizes.
(define (show-points! s parts points) (settle! s parts (panes-with (map part-pane parts) points)))
(define (settle! s parts panes)
  (define before (split-view-value s))
  (for ([p (in-list parts)] [now (in-list panes)])
    (define collapsed? (and (pane-collapsed? now) #t))
    (unless (eq? collapsed? (and (pane-collapsed? (part-pane p)) #t)) (collapse! s p collapsed?)))
  (define after (for/fold ([h before]) ([n (in-list panes)]) (hash-set h (pane-id n) (pane-size n))))
  (unless (equal? before after)
    (set-uncontrolled! s 'value after)
    (invalidate! s '(measure paint accessibility))
    (run-callback! s 'on-change after)))
(define (collapse! s p collapsed?)
  (when (split-item? (part-element p)) (set-uncontrolled! (part-element p) 'collapsed? collapsed?))
  (invalidate! s '(measure paint accessibility))
  (run-callback! s 'on-collapse (part-id p) collapsed?))

;; ---- a divider --------------------------------------------------------------------------------------------

;; Where the divider is among the panes shown now, with those and their points; #f once it is behind none.
(define (call-with-place d f)
  (define s (element-parent d))
  (define parts (if s (shown-parts s) '()))
  (define i (index-where parts (lambda (p) (equal? (part-id p) (property d 'after)))))
  (and i (< (add1 i) (length parts)) (f s parts (points-of s parts) i)))
(define (move-by! d by) (call-with-place d (lambda (s parts points i) (show-points! s parts (move-divider (map part-pane parts) points i by)))))
;; The pane before the divider gets n points, or as near as the two beside it allow.
(define (move-to! d n)
  (call-with-place d (lambda (s parts points i)
    (define-values (lo hi) (divider-range (map part-pane parts) points i))
    (move-by! d (- (max lo (min hi (inexact->exact (round n)))) (list-ref points i))))))
(define (reset! d)
  (call-with-place d (lambda (s parts points i)
    (define-values (a b) (values (list-ref points i) (list-ref points (add1 i))))
    (define-values (first-size second-size) (values (part-declared (list-ref parts i)) (part-declared (list-ref parts (add1 i)))))
    (move-to! d (cond [(real? first-size) first-size]
                      [(real? second-size) (max 0 (- (+ a b) second-size))]
                      [else (quotient (+ a b) 2)])))))
;; Return: what has collapsed beside the divider opens, or else the pane that can collapses, the one before it first.
(define (collapsible-beside parts i)
  (define two (filter (lambda (p) (pane-collapsible? (part-pane p))) (list (list-ref parts i) (list-ref parts (add1 i)))))
  (or (findf (lambda (p) (pane-collapsed? (part-pane p))) two) (and (pair? two) (car two))))
(define (toggle! d)
  (call-with-place d (lambda (s parts points i)
    (define p (collapsible-beside parts i))
    (and p (begin (collapse! s p (not (pane-collapsed? (part-pane p)))) #t)))))

(define (divider-event d e)
  (define s (element-parent d))
  (define (at) (let ([b (element-bounds d)]) (if (across? s) (+ (rect-x b) (event-x e)) (+ (rect-y b) (event-y e)))))
  (define sign (if (rtl? s) -1 1))
  (case (and s (event-type e))
    [(pointer-down)
     (cond
       [(not (eq? (pointer-event-button e) 'left)) #f]
       [else
        (claim-press! d)
        (if (= (pointer-event-clicks e) 2)
            (begin (data! d 'drag #f) (reset! d))
            ;; a drag goes from where all stood when it began, so what it pushed or collapsed comes back with it
            (call-with-place d (lambda (s parts points i) (data! d 'drag (list (at) (map part-pane parts) points)))))
        #t])]
    [(pointer-move)
     (define drag (data d 'drag))
     (when (and drag (has-state? d 'pressed))
       (define-values (from panes points) (apply values drag))
       (call-with-place d
         (lambda (s parts now i)
           ;; panes that came, went or got other room meanwhile end it
           (if (and (equal? (map pane-id panes) (map part-id parts)) (= (apply + points) (apply + now)))
               (let ([to (move-divider panes points i (inexact->exact (round (* sign (- (at) from)))))])
                 (unless (equal? to now) (settle! s parts (panes-with panes to))))
               (data! d 'drag #f)))))
     #t]
    [(pointer-up) (data! d 'drag #f) #t]
    [(key-down)
     (define key (let ([k (key-event-key e)]) (if (rtl? s) (case k [(left) 'right] [(right) 'left] [else k]) k)))
     (define step (if (mod? e 'shift) 1 16))
     (define-values (less more) (if (across? s) (values 'left 'right) (values 'up 'down)))
     (cond [(eq? key less) (move-by! d (- step)) #t]
           [(eq? key more) (move-by! d step) #t]
           [(eq? key 'home) (move-to! d 0) #t]
           [(eq? key 'end) (move-to! d (extent s)) #t]
           [(eq? key 'enter) (toggle! d)]
           [else #f])]
    [else #f]))

;; What a person calls the divider: what the split view was told, or the names of the panes it is between.
(define (divider-name s parts i)
  (or (property s 'divider-name)
      (let ([names (filter values (for/list ([p (in-list (list (list-ref parts i) (list-ref parts (add1 i))))]) (property (part-element p) 'name)))])
        (and (pair? names) (string-join names ", ")))))

(define (draw-split-divider! g d look #:focused? [focused? #f] #:horizontal? [horizontal? #t] #:ring [ring look])
  (define c (look-ref look 'background))
  (when c
    (if horizontal?
        (fill-rect! g c (+ (rect-x d) (quotient (rect-w d) 2)) (rect-y d) 1 (rect-h d))
        (fill-rect! g c (rect-x d) (+ (rect-y d) (quotient (rect-h d) 2)) (rect-w d) 1)))
  ;; the ring stays in the divider, which is all that is painted again when the focus leaves it
  (when focused?
    (define m (+ (look-ref ring 'focus-width 2) (look-ref ring 'focus-gap 1)))
    (draw-look! g (+ (rect-x d) m) (+ (rect-y d) m) (max 0 (- (rect-w d) (* 2 m))) (max 0 (- (rect-h d) (* 2 m))) ring draw-focus-ring!)))

(define-element split-divider
  #:properties (append look-properties
                       (properties [padding-x 'divider-reach measure paint] [after #f #:undescribed] [across? #t paint accessibility #:undescribed #:contract boolean?]))
  #:paint (lambda (d g w h)
            (draw-split-divider! g (rect 0 0 w h) (element-look d) #:focused? (focused? d) #:ring (ring-look d (element-look d)) #:horizontal? (property d 'across?)))
  #:on-event divider-event
  #:cursor (lambda (d x y) (if (property d 'across?) 'col-resize 'row-resize))
  #:focusable? #t
  #:role 'splitter
  #:semantics
  (lambda (d)
    (define states (if (property d 'across?) '(horizontal) '(vertical)))
    (define (set-value v) (when (rational? v) (move-to! d v)))
    (or (call-with-place d
          (lambda (s parts points i)
            (define-values (lo hi) (divider-range (map part-pane parts) points i))
            (define beside (map part-element (list (list-ref parts i) (list-ref parts (add1 i)))))
            (define p (collapsible-beside parts i))
            (define actions (hasheq 'set-value set-value))
            (semantics #:role 'splitter #:name (divider-name s parts i) #:value (list-ref points i) #:states states
                       #:relations (hasheq 'controls beside)
                       #:extras (list (cons 'min lo) (cons 'max hi))
                       #:actions (cond [(not p) actions]
                                       [(pane-collapsed? (part-pane p)) (hash-set actions 'expand (lambda (_) (toggle! d)))]
                                       [else (hash-set actions 'collapse (lambda (_) (toggle! d)))]))))
        (semantics #:role 'splitter #:states states))))

;; ---- the split view ---------------------------------------------------------------------------------------

(struct divider-key (after) #:transparent)      ; so that a divider is never taken for a pane that has no key

;; The panes with their dividers between them. A divider is made once for the pane it is behind.
(define (dividers-for! s parts)
  (define was (data s 'dividers (hash)))
  (define now
    (for/hash ([p (in-list (if (pair? parts) (drop-right parts 1) '()))])
      (define id (part-id p))
      (values id (hash-ref was id (lambda () (split-divider #:key (divider-key id) #:after id))))))
  (data! s 'dividers now)
  (for ([d (in-hash-values now)]) (set-property! d 'across? (across? s)))
  (define children
    (append* (for/list ([p (in-list (all-parts s))])
               (define d (hash-ref now (part-id p) #f))
               (if d (list (part-element p) d) (list (part-element p))))))
  (unless (equal? children (element-children s)) (set-children! s children))
  (map (lambda (p) (hash-ref now (part-id p) #f)) parts))

(define (split-layout s c)
  (define w (if (infinite? (constraints-max-w c)) 600 (constraints-max-w c)))
  (define h (if (infinite? (constraints-max-h c)) 400 (constraints-max-h c)))
  (define parts (shown-parts s))
  (define ids (map part-id (all-parts s)))
  (define twice (check-duplicates ids))
  (when twice (element-error s (raise-arguments-error 'split-view "two panes have one id" "id" twice)))
  (define dividers (dividers-for! s parts))
  (define first-divider (findf values dividers))
  (when first-divider (data! s 'reach (look-ref (element-look first-divider) 'padding-x)))
  (define len (if (across? s) w h))
  (define points (share-room (map part-pane parts) (room-for s parts len)))
  (define (put! k at n)
    (layout-child! k (if (across? s) (tight n h) (tight w n)))
    (cond [(not (across? s)) (place-child! k 0 at)]
          [(rtl? s) (place-child! k (- w at n) 0)]
          [else (place-child! k at 0)]))
  (for/fold ([at 0]) ([p (in-list parts)] [n (in-list points)] [d (in-list dividers)])
    (put! (part-element p) at n)
    (cond [d (put! d (+ at n) (grip s)) (+ at n (grip s))]
          [else (+ at n)]))
  (size w h))

(define (split-intrinsic s)
  (define parts (shown-parts s))
  (define sizes (for/list ([p (in-list parts)]) (intrinsic-size (part-element p))))
  (define-values (along other) (if (across? s) (values size-w size-h) (values size-h size-w)))
  (define len
    (for/fold ([n (* (grip s) (max 0 (sub1 (length parts))))]) ([p (in-list parts)] [z (in-list sizes)])
      (define wanted (pane-size (part-pane p)))
      (+ n (cond [(pane-collapsed? (part-pane p)) 0] [(real? wanted) wanted] [else (along z)]))))
  (define thick (for/fold ([m 0]) ([z (in-list sizes)]) (max m (other z))))
  (if (across? s) (size len thick) (size thick len)))

(define-element split-view
  ;; each pane is cut to its own bounds: a repaint boundary (design §6), as it is a relayout
  ;; boundary by being laid out tight
  #:child-boundaries? #t
  #:properties (properties [orientation 'horizontal measure accessibility #:contract (or/c 'horizontal 'vertical)]
                           [value (hash) measure paint accessibility #:contract (and/c hash? immutable? (hash/c any/c pane-size/c #:flat? #t))]
                           [on-change #f #:contract (or/c #f (takes/c (-> hash? any)))]
                           [on-collapse #f #:contract (or/c #f (takes/c (-> any/c boolean? any)))]
                           [panes #f measure #:undescribed #:contract (or/c #f (listof pane?))]
                           [divider-name #f accessibility #:contract (or/c #f string?)])
  #:intrinsic split-intrinsic
  #:layout split-layout
  ;; given the focus itself, it passes it to its first divider
  #:on-event (lambda (s e)
               (and (eq? (event-type e) 'focus)
                    (let ([r (element-root-of s)]) (and r (eq? (root-focused r) s)))
                    (split-view-focus-divider! s)
                    #t))
  #:role 'group)
