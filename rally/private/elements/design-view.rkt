#lang racket/base
;; A design on the screen (rally #657): what is in it looks as it does in a program and is not worked. A click chooses the control under the
;; pointer, a double click opens its code, and what is dropped comes with the place in the design where it would go.
;;
;;   (design-view child #:selected part #:on-select proc #:on-open proc #:takes? proc #:on-drop proc #:part-of proc)
;;
;; This is the element. The control of controls/design-view.rkt adds how much may stand in each control (#:room), from the list of them.
;;
;; A part is the place in the code that made a control: the srcloc of the call, which is known for a module that live-require has loaded
;; (runtime/reload.rkt). All that one call makes, a button with its label, is one part, and so is each control that it makes when it runs
;; several times. #:part-of gives other parts, for a design that comes from somewhere else.
;;
;; The design is in a holder, whose children take no focus and are no nodes for a screen reader, and a sheet over it gets every
;; press and key. The sheet gives a screen reader the parts, as a tree. Marks on the sheet follow the design at the end of each frame.
(require "../base/contract.rkt" racket/list "../base/geom.rkt" (only-in "../tree/element.rkt" [element-control made-by]) (except-in "../tree/element.rkt" element-control) "../tree/constructor.rkt" "../tree/semantics.rkt" "../tree/drag.rkt" "../tree/invoker.rkt"
         "../mechanisms/accessibility.rkt" "../mechanisms/input.rkt" (only-in "../mechanisms/layout.rkt" layout-child! place-child! intrinsic-size min-content-width)
         "../drawing/gfx.rkt" (only-in "../drawing/color.rkt" color-with-alpha) (only-in "../drawing/theme.rkt" theme-color)
         "../runtime/root.rkt" "../runtime/inspection.rkt" (only-in "../runtime/reload.rkt" element-sources)
         (only-in "../runtime/element-services.rkt" element-theme element-root-of element-shown-bounds))
(provide (rename-out [make-design-view design-view]) design-view-type
         (contract-out
          [design-view? (-> any/c boolean?)]
          [element-part (-> element? (or/c #f srcloc?))]
          [struct design-part ([part any/c])]
          [struct design-place ([in any/c] [before any/c])]))

(struct design-part (part) #:transparent)          ; what is dragged when a part is
(struct design-place (in before) #:transparent)    ; the part it goes into, #f for a design with nothing in it; and the one that it goes in front of, #f for the end

(define (element-part el) (let ([at (element-sources el)]) (and (pair? at) (car at))))

;; ---- the parts --------------------------------------------------------------------------------------

;; One on the screen: its element, the outermost that has the part, and those inside it
(struct shown (part el inside))
(define (part-of* v el) (invoke-callback #:default #f #:element v #:name 'part-of (property v 'part-of) el))
(define (holder-of v) (first (element-children v)))
(define (sheet-of v) (second (element-children v)))
(define (parts-of v)
  (let in ([el (holder-of v)] [around #f])
    (append* (for/list ([k (in-list (element-children el))] #:when (element-visible? k))
               (define p (part-of* v k))
               (if (and p (not (equal? p around)))
                   (list (shown p k (in k p)))
                   (in k around))))))
(define (all-of parts) (append* (for/list ([s (in-list parts)]) (cons s (all-of (shown-inside s))))))
;; Where one shows, in the sheet's coordinates
(define (box-of v s)
  (define at (element-shown-bounds v))
  (rect-translate (element-shown-bounds (shown-el s)) (- (rect-x at)) (- (rect-y at))))
;; Those under a point, the innermost first. One that lies over another of the same parent is found and not that.
(define (parts-at v x y)
  (let in ([parts (parts-of v)] [found '()])
    (define s (for/last ([s (in-list parts)] #:when (rect-contains? (box-of v s) x y)) s))
    (if s (in (shown-inside s) (cons s found)) found)))

;; ---- choosing ---------------------------------------------------------------------------------------

(define (tell v name . args) (let ([proc (property v name)]) (when proc (apply invoke-callback #:element v #:name name proc args))))
(define (select! v p)
  (unless (equal? p (property v 'selected))
    (set-uncontrolled! v 'selected p)
    (tell v 'on-select p))
  (mark! v))

;; The marks follow what is chosen and where it is. A frame hook, since a design changes size, scrolls and is made again without the sheet.
(define (mark! v)
  (define p (property v 'selected))
  (define now (if p (for/list ([s (in-list (all-of (parts-of v)))] #:when (equal? (shown-part s) p)) (box-of v s)) '()))
  (unless (equal? now (property (sheet-of v) 'marks)) (set-property! (sheet-of v) 'marks now)))

(define (sheet-event sheet e)
  (define v (element-parent sheet))
  (define (now) (all-of (parts-of v)))
  (define (go! s) (when s (select! v (shown-part s))) #t)
  (cond
    [(pointer-event? e)
     (case (event-type e)
       [(pointer-down)
        (root-focus! (element-root-of v) sheet)
        (define found (parts-at v (event-x e) (event-y e)))
        (select! v (and (pair? found) (shown-part (first found))))]
       [(click) (when (and (eqv? (pointer-event-clicks e) 2) (property v 'selected)) (tell v 'on-open (property v 'selected)))]
       [else (void)])
     ;; a press on the right goes on, to the menu that the program gave the design
     (not (eq? (pointer-event-button e) 'right))]
    [(and (key-event? e) (eq? (key-event-type e) 'key-down) (null? (key-event-mods e)))
     (define order (now))
     (define at (index-where order (lambda (s) (equal? (shown-part s) (property v 'selected)))))
     (define (step by) (go! (cond [(null? order) #f] [at (list-ref order (max 0 (min (sub1 (length order)) (+ at by))))] [else (first order)])))
     (case (key-event-key e)
       [(down) (step 1)]
       [(up) (step -1)]
       [(home) (go! (and (pair? order) (first order)))]
       [(end) (go! (and (pair? order) (last order)))]
       ;; out of a part, and into it
       [(left) (go! (and at (findf (lambda (s) (memq (list-ref order at) (shown-inside s))) order)))]
       [(right) (go! (and at (let ([k (shown-inside (list-ref order at))]) (and (pair? k) (first k)))))]
       [(return enter #\return) (and at (begin (tell v 'on-open (property v 'selected)) #t))]
       [else #f])]
    [else #f]))

;; ---- dropping ---------------------------------------------------------------------------------------

;; Where a drop at a point goes: the part it goes into, as shown, or #f for an empty design; the one that comes after it there, or #f;
;; and the line that says so. #f where nothing has room. moving: the part that is dragged, or #f.
(struct landing (in before line))
(define (landing-at v x y moving)
  (define parts (parts-of v))
  (define (room? s)
    (< (length (shown-inside s)) ((property v 'room) (shown-el s))))
  (define under
    (let ([found (parts-at v x y)])
      (if (null? found) (if (pair? parts) (list (last parts)) '()) found)))
  ;; not into itself: what is around it takes it
  (define outside (let ([itself (and moving (memf (lambda (s) (equal? (shown-part s) moving)) (reverse under)))])
                    (if itself (filter (lambda (s) (not (memq s itself))) under) under)))
  (define into (findf (lambda (s) (or (room? s) (and moving (for/or ([k (in-list (shown-inside s))]) (equal? (shown-part k) moving))))) outside))
  (cond
    [(null? parts) (landing #f #f (rect 0 0 (rect-w (element-bounds v)) 2))]
    [(not into) #f]
    [else
     (define its (shown-inside into))
     (define across (way-of (shown-el into)))
     (define rtl? (eq? (property (shown-el into) 'direction) 'rtl))
     (define (middle-x b) (+ (rect-x b) (/ (rect-w b) 2)))
     (define (before-x? b) (if rtl? (> x (middle-x b)) (< x (middle-x b))))
     (define next
       (for/first ([k (in-list its)]
                   #:when (let ([b (box-of v k)])
                            (case across
                              [(down) (< y (+ (rect-y b) (/ (rect-h b) 2)))]
                              [(across) (before-x? b)]
                              [else (or (< y (rect-y b)) (and (< y (rect-bottom b)) (before-x? b)))])))
         k))
     (define at (index-where its (lambda (k) (equal? (shown-part k) moving))))
     ;; where it is already
     (define stays? (and moving at (or (and next (equal? (shown-part next) moving))
                                       (eq? next (and (< (add1 at) (length its)) (list-ref its (add1 at)))))))
     (and (not stays?)
          (landing into next (line-of (box-of v into) (and next (box-of v next)) (and (pair? its) (box-of v (last its))) (eq? across 'down) rtl?)))]))
;; How what is in a container lies: 'down, 'across, or 'both, in lines
(define (way-of el)
  (define its (element-type el))
  (cond [(memq (or (made-by el) (element-type-name its)) '(grid wrap-row)) 'both]
        [(type-property its 'orientation) (if (eq? (property el 'orientation) 'horizontal) 'across 'down)]
        [else 'down]))
;; box: the container's; next, end: those of the one after it and the last one there, or #f
(define (line-of box next end down? rtl?)
  (define-values (x y) (values (rect-x box) (rect-y box)))
  (cond
    [(and down? next) (rect x (- (rect-y next) 3) (rect-w box) 2)]
    [(and down? end) (rect x (+ (rect-bottom end) 1) (rect-w box) 2)]
    [next (rect (if rtl? (+ (rect-right next) 1) (- (rect-x next) 3)) (rect-y next) 2 (rect-h next))]
    [end (rect (if rtl? (- (rect-x end) 3) (+ (rect-right end) 1)) (rect-y end) 2 (rect-h end))]
    [else (rect x y (rect-w box) (max 2 (rect-h box)))]))

(define (moved-part v e)
  (define dragged (drag-data-value (drop-event-data e)))
  (and (design-part? dragged) (design-part-part dragged)))
(define (sheet-drop sheet)
  (define v (element-parent sheet))
  (define (show! line) (unless (equal? line (property sheet 'line)) (set-property! sheet 'line line)))
  (define (landing-for e)
    (define value (drag-data-value (drop-event-data e)))
    (and value (property v 'on-drop)
         (invoke-callback #:default #f #:element v #:name 'takes? (property v 'takes?) value)
         (landing-at v (drop-event-x e) (drop-event-y e) (moved-part v e))))
  (drop-target #:over (lambda (e)
                        (define l (landing-for e))
                        (show! (and l (landing-line l)))
                        (and l (if (moved-part v e) 'move (drop-event-action e))))
               #:on-leave (lambda () (show! #f))
               #:on-drop (lambda (e _action)
                           (define l (landing-for e))
                           (when l
                             (define (of s) (and s (shown-part s)))
                             (tell v 'on-drop (drag-data-value (drop-event-data e)) (design-place (of (landing-in l)) (of (landing-before l))))))))

;; ---- the elements -----------------------------------------------------------------------------------

(define (only el) (let ([k (element-children el)]) (and (pair? k) (car k))))
(define-element holder
  #:intrinsic (lambda (el) (if (only el) (intrinsic-size (only el)) (size 0 0)))
  #:min-content (lambda (el) (if (only el) (min-content-width (only el)) 0))
  #:layout (lambda (el c)
             (cond [(only el) => (lambda (k) (define s (layout-child! k c)) (place-child! k 0 0) (constraints-clamp c s))]
                   [else (constraints-clamp c (size 0 0))]))
  #:hit (lambda (el x y) #f)
  #:exclude-children? #t)

(define-element sheet
  #:properties (properties [marks '() paint accessibility] [line #f paint])
  #:focusable? #t
  #:paint (lambda (el g w h)
            (define accent (theme-color (element-theme el) 'accent))
            (for ([b (in-list (property el 'marks))])
              (fill-rect! g (color-with-alpha accent 0.12) (rect-x b) (rect-y b) (rect-w b) (rect-h b))
              (stroke-rect! g accent 2 (rect-x b) (rect-y b) (rect-w b) (rect-h b)))
            (define line (property el 'line))
            (when line (fill-rect! g (if (> (min (rect-w line) (rect-h line)) 2) (color-with-alpha accent 0.25) accent) (rect-x line) (rect-y line) (rect-w line) (rect-h line))))
  #:cursor (lambda (el x y) 'default)
  #:on-event (lambda (el e) (sheet-event el e))
  #:drag (lambda (el x y)
           (define v (element-parent el))
           (define found (parts-at v x y))
           (and (pair? found) (property v 'on-drop)
                (drag (drag-data #:value (design-part (shown-part (first found)))) #:actions '(move) #:within-window? #t)))
  #:drop (lambda (el) (sheet-drop el))
  #:semantics (lambda (el) (semantics #:role 'tree #:name (property (element-parent el) 'name)))
  #:rows (lambda (el)
           (define v (element-parent el))
           (define chosen (property v 'selected))
           (let rows ([parts (parts-of v)] [level 1])
             (append* (for/list ([s (in-list parts)] [i (in-naturals 1)])
                        (cons (vnode (key-of el (shown-el s)) 'tree-item (element-title (shown-el s)) #:bounds (box-of v s) #:level level #:position i #:set-size (length parts)
                                     #:states (if (equal? (shown-part s) chosen) '(selected) '())
                                     #:actions (hasheq 'press (lambda (_) (select! v (shown-part s)))))
                              (rows (shown-inside s) (add1 level)))))))
  #:active-row (lambda (el)
                 (define v (element-parent el))
                 (define chosen (property v 'selected))
                 (define s (and chosen (findf (lambda (s) (equal? (shown-part s) chosen)) (all-of (parts-of v)))))
                 (and s (key-of el (shown-el s)))))
(define (key-of _sheet el) (element-id el))

(define-element design-view
  #:properties (properties [selected #f paint accessibility #:undescribed]
                           [part-of element-part #:undescribed #:contract (procedure-arity-includes/c 1)]
                           [room (lambda (el) +inf.0) #:undescribed #:contract (procedure-arity-includes/c 1)]     ; an element -> how many parts it holds
                           [takes? (lambda (value) #t) #:undescribed #:contract (procedure-arity-includes/c 1)]
                           [on-select #f #:undescribed #:contract (or/c #f (procedure-arity-includes/c 1))]
                           [on-open #f #:undescribed #:contract (or/c #f (procedure-arity-includes/c 1))]
                           [on-drop #f #:undescribed #:contract (or/c #f (procedure-arity-includes/c 2))])
  #:repaint-boundary? #t
  #:intrinsic (lambda (el) (intrinsic-size (holder-of el)))
  #:min-content (lambda (el) (min-content-width (holder-of el)))
  #:layout (lambda (el c)
             (define s (layout-child! (holder-of el) c))
             (layout-child! (sheet-of el) (tight (size-w s) (size-h s)))
             (place-child! (holder-of el) 0 0) (place-child! (sheet-of el) 0 0)
             s))
(define-constructor make-design-view design-view-type '() '()
  (element-constructor-of 'design-view
    (make-keyword-procedure
     (lambda (kws vals child)
       (define v (keyword-apply design-view kws vals (list (holder child) (sheet))))
       (while-attached! v (lambda ()
                            (define r (element-root-of v))
                            (define (follow _) (mark! v))
                            (root-add-frame-hook! r follow)
                            (lambda () (root-remove-frame-hook! r follow))))
       v))
    design-view-type #:rest (list element?)))
