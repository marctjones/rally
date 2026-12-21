#lang racket/base
;; The items view (layer 4; design §6 "virtual-stack", §11): one virtualized view of rows over an
;; item source (items.rkt), so a list and a tree are the same control with different data. Only the
;; rows in view are drawn or reported to assistive technology, so 100,000 rows cost what 30 do.
;;
;;   (items-view #:source (tree-source roots children #:label name-of #:icon icon-of #:key path-of)
;;               #:expanded (hash) #:selected key
;;               #:on-select (lambda (el item) ...) #:on-activate (lambda (el item) ...)
;;               #:on-expand (lambda (el item open?) ...))
;;   (items-view-scroll-to! el key)   make the row with that key visible, opening nothing
;;   (items-view-rows el)             the rows showing (items.rkt)
;;   (items-view-expand! el key open?)
;;
;; Keys (the WAI-ARIA tree pattern): Up, Down, Page Up, Page Down, Home, End move the selection;
;; Right opens a closed row or moves to its first child; Left closes an open row or moves to its
;; parent; Enter activates; typing jumps to the next row whose label starts with what was typed
;; (letters typed within a second add up). The pointer: a press selects, a press on the chevron
;; opens or closes, a double click opens or closes and activates; the wheel scrolls.
;; Selection and open rows are keys, so they survive the source changing under them. When a branch
;; closes over the selected row, its root takes the selection.
;;
;; Control theme parts: 'selected-row, 'hover-row, 'selected-hover-row (backgrounds), 'indicator
;; (the selected row's accent bar), 'expander (the chevron's colour).
(require racket/contract/base racket/math racket/string "../geom.rkt" "../gfx.rkt" "../element.rkt" "../root.rkt" "../input.rkt"
         "../items.rkt" "../icon.rkt" (only-in "../a11y.rkt" vnode)
         (only-in "../look.rkt" text-size fit-text)
         "base.rkt" (only-in "simple.rkt" draw-focus-ring*))
(provide items-view items-view-class items-view? items-view-scroll-to! items-view-rows items-view-top
         items-view-expand! items-view-visible-rows draw-items-view*)

(define indent 16) (define chevron 12) (define icon-size 16) (define pad-x 8) (define gap 6)

;; ---- rows ---------------------------------------------------------------------------------------

(define (items-view-rows el)
  (define src (prop-ref el 'source)) (define ex (prop-ref el 'expanded))
  (define c (hash-ref (element-data el) 'rows #f))
  (if (and c (eq? (car c) src) (eq? (cadr c) ex))
      (caddr c)
      (let ([rs (source-rows src ex)])
        (hash-set! (element-data el) 'rows (list src ex rs))
        rs)))
(define (n-rows el) (rows-count (items-view-rows el)))
(define (row-h el) (or (prop-ref el 'row-height) (look-ref (element-look el) 'control-height 24)))
(define (items-view-top el) (hash-ref (element-data el) 'top 0))
(define (rows-in-view el) (max 1 (quotient (exact-floor (rect-h (element-bounds el))) (row-h el))))
(define (items-view-visible-rows el) (rows-in-view el))
(define (selected-index el)
  (define k (prop-ref el 'selected))
  (and k (rows-index (items-view-rows el) k)))

(define (set-top! el t)
  (define t* (max 0 (min t (max 0 (- (n-rows el) (rows-in-view el))))))
  (unless (= t* (items-view-top el))
    (hash-set! (element-data el) 'top t*)
    (invalidate! el '(paint a11y))))
(define (scroll-to-index! el i)
  (define top (items-view-top el))
  (cond [(< i top) (set-top! el i)]
        [(>= i (+ top (rows-in-view el))) (set-top! el (add1 (- i (rows-in-view el))))]))
(define (items-view-scroll-to! el key)
  (define i (rows-index (items-view-rows el) key))
  (when i (scroll-to-index! el i)))

(define (select-index! el i)
  (define n (n-rows el))
  (when (positive? n)
    (define i* (max 0 (min (sub1 n) i)))
    (define r (rows-ref (items-view-rows el) i*))
    (scroll-to-index! el i*)
    (unless (equal? (row-key r) (prop-ref el 'selected))
      (set-uncontrolled! el 'selected (row-key r))
      (invalidate! el '(paint a11y))
      (define f (prop-ref el 'on-select))
      (when f (f (row-item r))))))

(define (items-view-expand! el key open?)
  (define ex (prop-ref el 'expanded))
  (unless (eq? (and (hash-ref ex key #f) #t) open?)
    (define rs (items-view-rows el))
    (define i (rows-index rs key))
    ;; closing over the selection moves it to the row that closes
    (define sel (selected-index el))
    (when (and (not open?) i sel (> sel i) (descends? rs sel i))
      (set-uncontrolled! el 'selected key))
    (set-uncontrolled! el 'expanded (if open? (hash-set ex key #t) (hash-remove ex key)))
    (invalidate! el '(paint a11y))
    (set-top! el (items-view-top el))
    (define f (prop-ref el 'on-expand))
    (when (and f i) (f (row-item (rows-ref rs i)) open?))))

(define (descends? rs i ancestor)
  (let loop ([p (rows-parent-index rs i)]) (and p (or (= p ancestor) (loop (rows-parent-index rs p))))))

(define (activate! el i)
  (define f (prop-ref el 'on-activate))
  (when (and f i (< -1 i (n-rows el))) (f (row-item (rows-ref (items-view-rows el) i)))))

;; ---- painting -----------------------------------------------------------------------------------

;; looks: a hash of the element's look and its parts' looks; tree?: whether rows have chevrons.
(define (draw-items-view* g w h rs top rh selected hover src looks #:tree? tree? #:focused? [focused? #f]
                          #:direction [direction 'ltr])
  (define look (hash-ref looks 'look))
  (define font (look-ref look 'font))
  (define bg (look-ref look 'background))
  (when bg (fill-rect! g bg 0 0 w h))
  (define rtl? (eq? direction 'rtl))
  (define (x-of x width) (if rtl? (- w x width) x))     ; start-relative to surface x
  (define icons? (for/or ([i (in-range top (min (rows-count rs) (+ top (quotient (exact-floor h) rh))))])
                   (source-icon src (row-item (rows-ref rs i)))))
  (for ([i (in-range top (min (rows-count rs) (+ top (quotient (exact-floor h) rh))))])
    (define r (rows-ref rs i))
    (define y (* (- i top) rh))
    (define sel? (eqv? i selected)) (define hov? (eqv? i hover))
    (define row-look (hash-ref looks (cond [(and sel? hov?) 'selected-hover-row] [sel? 'selected-row]
                                           [hov? 'hover-row] [else 'look])))
    (define rbg (and (or sel? hov?) (look-ref row-look 'background)))
    (define radius (look-ref look 'radius 0))
    (when rbg (fill-rounded-rect! g rbg 4 (+ y 2) (- w 8) (- rh 4) (max radius 0.01)))
    (when sel?
      (define bar (look-ref (hash-ref looks 'indicator) 'background))
      (when bar (fill-rounded-rect! g bar (x-of 4 3) (+ y (quotient rh 4)) 3 (- rh (* 2 (quotient rh 4))) 1.5)))
    (define x0 (+ pad-x (* indent (row-depth r))))
    (define x1
      (cond
        [tree?
         (unless (eq? (row-kind r) 'leaf)
           (draw-icon! g (if (eq? (row-kind r) 'expanded) 'chevron-down 'chevron-right)
                       (x-of x0 chevron) (+ y (quotient (- rh chevron) 2)) chevron
                       (look-ref (hash-ref looks 'expander) 'foreground) #:direction direction))
         (+ x0 chevron gap)]
        [else x0]))
    (define x2
      (cond [icons?
             (define name (source-icon src (row-item r)))
             (when name (draw-icon! g name (x-of x1 icon-size) (+ y (quotient (- rh icon-size) 2)) icon-size
                                    (look-ref row-look 'foreground) #:direction direction))
             (+ x1 icon-size gap)]
            [else x1]))
    (define s (fit-text g (source-label src (row-item r)) (max 0 (- w x2 pad-x)) font))
    (define-values (tw th) (text-size g s font))
    (draw-text! g s (x-of x2 tw) (+ y (floor (/ (- rh th) 2))) font (look-ref row-look 'foreground))
    (when (and sel? focused?) (draw-focus-ring* g 5 (+ y 3) (- w 10) (- rh 6) look)))
  (when (look-ref look 'border)
    (stroke-rect! g (look-ref look 'border) 1 0.5 0.5 (- w 1) (- h 1))))

(define (looks-of el)
  (hasheq 'look (element-look el) 'selected-row (element-look el 'selected-row)
          'hover-row (element-look el 'hover-row) 'selected-hover-row (element-look el 'selected-hover-row)
          'indicator (element-look el 'indicator) 'expander (element-look el 'expander)))

;; ---- events -------------------------------------------------------------------------------------

(define (row-at el y)
  (define i (+ (items-view-top el) (quotient (exact-floor (max 0 y)) (row-h el))))
  (and (< i (n-rows el)) i))

;; Whether x (element coordinates) is on row i's chevron.
(define (on-chevron? el i x)
  (define r (rows-ref (items-view-rows el) i))
  (define x0 (+ pad-x (* indent (row-depth r))))
  (define w (rect-w (element-bounds el)))
  (define sx (if (eq? (prop-ref el 'direction) 'rtl) (- w x) x))
  (and (source-tree? (prop-ref el 'source)) (not (eq? (row-kind r) 'leaf))
       (<= (- x0 4) sx (+ x0 chevron 4))))

(define (toggle! el i)
  (define r (rows-ref (items-view-rows el) i))
  (unless (eq? (row-kind r) 'leaf) (items-view-expand! el (row-key r) (eq? (row-kind r) 'collapsed))))

(define type-ahead-ms 1000)
(define (type-ahead! el ch time)
  (define d (element-data el))
  (define prev (hash-ref d 'typed #f))
  (define prefix (string-downcase
                  (if (and prev (< (- time (cdr prev)) type-ahead-ms)) (string-append (car prev) (string ch)) (string ch))))
  (hash-set! d 'typed (cons prefix time))
  (define rs (items-view-rows el)) (define n (rows-count rs)) (define src (prop-ref el 'source))
  (define from (or (selected-index el) -1))
  ;; a longer prefix may still match the selected row; one letter moves on
  (define start (if (> (string-length prefix) 1) (max from 0) (add1 from)))
  (define hit
    (for/first ([k (in-range n)]
                #:when (string-prefix? (string-downcase (source-label src (row-item (rows-ref rs (modulo (+ start k) n)))))
                                       prefix))
      (modulo (+ start k) n)))
  (when hit (select-index! el hit)))

(define (on-event el e)
  (define rs (items-view-rows el))
  (define sel (selected-index el))
  (define rtl? (eq? (prop-ref el 'direction) 'rtl))
  (case (ev-type e)
    [(key-down)
     (define k (ev-key e))
     (define k* (if rtl? (case k [(left) 'right] [(right) 'left] [else k]) k))
     (case k*
       [(down) (select-index! el (if sel (add1 sel) 0)) #t]
       [(up) (select-index! el (if sel (sub1 sel) 0)) #t]
       [(page-down next) (select-index! el (+ (or sel 0) (rows-in-view el))) #t]
       [(page-up prior) (select-index! el (- (or sel 0) (rows-in-view el))) #t]
       [(home) (select-index! el 0) #t]
       [(end) (select-index! el (sub1 (n-rows el))) #t]
       [(right)
        (when sel
          (case (row-kind (rows-ref rs sel))
            [(collapsed) (toggle! el sel)]
            [(expanded) (select-index! el (add1 sel))]))
        #t]
       [(left)
        (when sel
          (cond [(eq? (row-kind (rows-ref rs sel)) 'expanded) (toggle! el sel)]
                [(rows-parent-index rs sel) => (lambda (p) (select-index! el p))]))
        #t]
       [(enter) (activate! el sel) #t]
       [else
        (cond [(and (char? k) (or (char-alphabetic? k) (char-numeric? k)) (null? (remq 'shift (ev-mods e))))
               (type-ahead! el k (ev-time e)) #t]
              [else #f])])]
    [(wheel) (set-top! el (+ (items-view-top el) (exact-round (ev-dy e)))) #t]
    [(pointer-down)
     (define i (row-at el (ev-y e)))
     (when i (if (on-chevron? el i (ev-x e)) (toggle! el i) (select-index! el i)))
     #t]
    [(click)
     (define i (row-at el (ev-y e)))
     (when (and i (= (ev-clicks e) 2) (not (on-chevron? el i (ev-x e))))
       (toggle! el i) (activate! el i))
     #t]
    [(pointer-move)
     (define i (row-at el (ev-y e)))
     (unless (eqv? i (hash-ref (element-data el) 'hover #f))
       (hash-set! (element-data el) 'hover i) (invalidate! el '(paint)))
     #f]
    [(pointer-leave) (hash-set! (element-data el) 'hover #f) (invalidate! el '(paint)) #f]
    [else #f]))

;; ---- accessibility ------------------------------------------------------------------------------

;; The rows in view as tree items (or list items): level, position among their siblings, and the
;; actions a screen reader offers.
(define (a11y-rows el)
  (define rs (items-view-rows el)) (define src (prop-ref el 'source)) (define tree? (source-tree? src))
  (define top (items-view-top el)) (define rh (row-h el)) (define w (rect-w (element-bounds el)))
  (define sel (selected-index el))
  (for/list ([i (in-range top (min (rows-count rs) (+ top (rows-in-view el))))])
    (define r (rows-ref rs i))
    (define-values (pos size)
      (cond
        [tree?
         (define p (rows-parent-index rs i))
         (define sibs (if p (source-children src (row-item (rows-ref rs p))) (source-roots src)))
         (values (add1 (or (for/first ([s (in-list sibs)] [k (in-naturals)] #:when (equal? (source-key src s) (row-key r))) k) 0))
                 (length sibs))]
        [else (values (add1 i) (rows-count rs))]))
    (vnode (row-key r) (if tree? 'tree-item 'list-item) (source-label src (row-item r))
           #:bounds (rect 0 (* (- i top) rh) w rh)
           #:states (append (if (eqv? i sel) '(selected) '())
                            (case (row-kind r) [(expanded) '(expanded)] [(collapsed) '(collapsed)] [else '()]))
           #:actions (let* ([key (row-key r)]
                            [idx (lambda () (rows-index (items-view-rows el) key))]
                            [a (hasheq 'select (lambda (arg) (let ([j (idx)]) (when j (select-index! el j))))
                                       'press (lambda (arg) (activate! el (idx))))])
                       (case (row-kind r)
                         [(collapsed) (hash-set a 'expand (lambda (arg) (items-view-expand! el key #t)))]
                         [(expanded) (hash-set a 'collapse (lambda (arg) (items-view-expand! el key #f)))]
                         [else a]))
           #:level (and tree? (add1 (row-depth r))) #:position pos #:set-size size)))

(define-element items-view
  #:props (append look-props
                  (props [source (list-source '()) measure paint a11y #:contract item-source?] [expanded (hash) paint a11y #:contract (and/c hash? immutable?)]
                         [selected #f paint a11y] [row-height #f measure paint #:contract (or/c #f (>/c 0))]
                         [on-select #f #:contract (callback/c 1)] [on-activate #f #:contract (callback/c 1)] [on-expand #f #:contract (callback/c 2)]))
  #:content 'source
  #:intrinsic (lambda (el) (size 200 (* 8 (row-h el))))
  #:paint (lambda (el g w h)
            (draw-items-view* g w h (items-view-rows el) (items-view-top el) (row-h el) (selected-index el)
                              (hash-ref (element-data el) 'hover #f) (prop-ref el 'source) (looks-of el)
                              #:tree? (source-tree? (prop-ref el 'source))
                              #:focused? (and (has-state? el 'focused) (element-enabled? el))
                              #:direction (prop-ref el 'direction)))
  #:on-event on-event
  #:focusable? #t
  #:role 'list
  #:a11y (hasheq 'children a11y-rows
                 'active (lambda (el) (prop-ref el 'selected))
                 ;; a tree reports itself as one; the class role is the flat case
                 'role (lambda (el) (if (source-tree? (prop-ref el 'source)) 'tree 'list))))
