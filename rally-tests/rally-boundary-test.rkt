#lang racket/base
;; Relayout and repaint boundaries (docs/DESIGN.md §6, "Containing a change"; rally #133, #147): how
;; far one change spreads, counted in layout hooks run, elements painted and damage.
(require rackunit racket/list
         "../rally/private/base/geom.rkt" "../rally/private/tree/element.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/runtime/root.rkt"
         "../rally/private/elements/text-field.rkt" "../rally/private/elements/scroll-area.rkt" "../rally/private/elements/split-pane.rkt"
         "../rally/private/theme/default.rkt" "../rally/private/host/headless.rkt")

;; What ran: the names of the elements whose layout hook ran, and of those painted.
(define laid '())
(define painted '())
(define (reset!) (set! laid '()) (set! painted '()))
(define (ran what) (sort (remove-duplicates what) symbol<?))

;; A leaf of a set size, and a column, both of which note their layout and their paint.
(define-element leaf
  #:properties (properties [name 'leaf] [w 10 measure] [h 10 measure] [tint 0 paint])
  #:intrinsic (lambda (el) (size (property el 'w) (property el 'h)))
  #:layout (lambda (el c) (set! laid (cons (property el 'name) laid))
             (constraints-clamp c (size (property el 'w) (property el 'h))))
  #:paint (lambda (el g w h) (set! painted (cons (property el 'name) painted))))
(define-element box
  #:properties (properties [name 'box] [orientation 'vertical measure] [gap 0 measure] [padding 0 measure]
                           [align 'start measure])
  #:intrinsic (element-type-intrinsic stack-type)
  #:layout (lambda (el c) (set! laid (cons (property el 'name) laid)) ((element-type-layout stack-type) el c))
  #:paint (lambda (el g w h) (set! painted (cons (property el 'name) painted))))

(define (inside? inner outer)
  (and (>= (rect-x inner) (rect-x outer)) (>= (rect-y inner) (rect-y outer))
       (<= (rect-right inner) (rect-right outer)) (<= (rect-bottom inner) (rect-bottom outer))))

(test-case "a size change inside a fixed-size pane lays out nothing outside it, and damages nothing outside it"
  (define field (leaf #:name 'field))
  (define pane (box #:name 'pane #:width 100 #:height 100 #:clip-children? #t
                    (box #:name 'inner field (leaf #:name 'below))))
  (define beside (box #:name 'beside #:width 100 #:height 100 (leaf #:name 'other)))
  (define top (box #:name 'top (box #:name 'row #:orientation 'horizontal pane beside)))
  (define hl (make-headless top #:width 300 #:height 200 #:theme light-theme))
  (reset!)
  (set-property! field 'h 30)
  (define damage (headless-frame! hl))
  (check-equal? (ran laid) '(field inner pane) "the climb stops at the pane")
  (check-equal? (rect-y (element-bounds (cadr (element-children (car (element-children pane)))))) 30
                "what is below the field moved")
  (check-true (pair? damage))
  (for ([d (in-list damage)]) (check-true (inside? d (element-absolute-bounds pane)) (format "~a" d)))
  (check-false (memq 'other painted)) (check-false (memq 'beside painted)))

(test-case "a keystroke in a text field inside a fixed-size pane lays out no element outside the pane"
  (define f (text-field "abc"))
  (define pane (box #:name 'pane #:width 200 #:height 100 #:clip-children? #t (box #:name 'inner f)))
  (define top (box #:name 'top (box #:name 'row #:orientation 'horizontal pane (box #:name 'beside (leaf #:name 'other)))))
  (define hl (make-headless top #:width 400 #:height 200 #:theme light-theme))
  (root-focus! (headless-root hl) f)
  (headless-frame! hl)
  (reset!)
  (headless-key! hl #\d)
  (define damage (headless-frame! hl))
  (check-equal? (text-field-value f) "abcd")
  (check-equal? (filter (lambda (n) (memq n '(top row beside other))) laid) '())
  (for ([d (in-list damage)]) (check-true (inside? d (element-absolute-bounds pane)) (format "~a" d)))
  (check-false (memq 'other painted)))

(test-case "a grid's auto track still follows its child: the climb passes a tight child whose natural size was asked"
  (define field (leaf #:name 'field #:w 20))
  (define g (grid #:columns (list auto (fr 1)) #:rows (list auto) field (leaf #:name 'rest #:grid-column 1)))
  (define hl (make-headless (box #:name 'top g) #:width 200 #:height 100 #:theme light-theme))
  (check-equal? (rect-w (element-bounds field)) 20)
  (set-property! field 'w 50)
  (headless-frame! hl)
  (check-equal? (rect-w (element-bounds field)) 50 "the track grew")
  (check-equal? (rect-x (element-bounds (cadr (element-children g)))) 50 "and its neighbour moved"))

(test-case "a type that declares itself a relayout boundary stops the climb, and sends on a size change of its own"
  (define-element fence
    #:properties (properties [name 'fence])
    #:relayout-boundary? #t
    #:layout (lambda (el c)
               (set! laid (cons 'fence laid))
               (define k (car (element-children el)))
               (begin0 (layout-child! k c) (place-child! k 0 0))))
  (define k (leaf #:name 'kid))
  (define f (fence k))
  (define after (leaf #:name 'after))
  (define hl (make-headless (box #:name 'top f after) #:width 200 #:height 100 #:theme light-theme))
  (reset!)
  (set-property! k 'tint 1)
  (invalidate! k '(measure))                     ; laid out again, at the size it had
  (headless-frame! hl)
  (check-equal? (ran laid) '(fence kid) "its size held: nothing above it ran")
  (reset!)
  (set-property! k 'h 40)
  (headless-frame! hl)
  (check-not-false (memq 'top laid) "its size changed: its parent was laid out after all")
  (check-equal? (rect-y (element-bounds after)) 40))

(test-case "boundaries inside boundaries, and one under a hidden ancestor"
  (define a (leaf #:name 'a)) (define b (leaf #:name 'b))
  (define inner (box #:name 'inner #:width 50 #:height 50 a))
  (define outer (box #:name 'outer #:width 100 #:height 100 inner b))
  (define hl (make-headless (box #:name 'top outer) #:width 200 #:height 200 #:theme light-theme))
  (reset!)
  (set-property! a 'h 20) (set-property! b 'h 20)
  (headless-frame! hl)
  (check-equal? (ran laid) '(a b inner outer) "each laid out once, the top not at all")
  (check-equal? (length laid) 4)
  ;; hidden: nothing is laid out; shown again: the change is there
  (set-property! outer 'visible? #f)
  (headless-frame! hl)
  (reset!)
  (set-property! a 'h 30)
  (headless-frame! hl)
  (check-equal? laid '())
  (set-property! outer 'visible? #t)
  (headless-frame! hl)
  (check-equal? (rect-h (element-bounds a)) 30))

(test-case "a tree no root holds is laid out from its top: the climb does not stop"
  (define a (leaf #:name 'a))
  (define pane (box #:name 'pane #:width 50 #:height 50 a))
  (define top (box #:name 'top pane))
  (layout-child! top (tight 100 100))
  (check-eq? (element-boundary? pane) #t)
  (set-property! a 'h 25)
  (check-true (flag? top 'measure))
  (layout-child! top (tight 100 100))
  (check-= (size-h (element-size a)) 25 0))

(test-case "repaint boundaries: what a scroll area has scrolled out of view damages nothing"
  (define rows (for/list ([i 40]) (leaf #:name (string->symbol (format "r~a" i)) #:w 80 #:h 20)))
  (define area (scroll-area (apply box #:name 'rows rows)))
  (define hl (make-headless (box #:name 'top #:width 120 #:height 100 #:align 'stretch
                                 (box #:name 'pane #:width 120 #:height 100 #:align 'stretch area))
                            #:width 200 #:height 200 #:theme light-theme))
  (reset!)
  (set-property! (list-ref rows 30) 'tint 1)       ; far below the view
  (check-equal? (headless-frame! hl) '() "no damage")
  (check-equal? painted '())
  (set-property! (list-ref rows 1) 'tint 1)
  (define damage (headless-frame! hl))
  (check-equal? (length damage) 1)
  (check-true (inside? (car damage) (element-absolute-bounds area))))

(test-case "a split pane's panes are boundaries: each is cut to its own bounds"
  ;; a pane whose content is wider than it is
  (define-element overflowing
    #:layout (lambda (el c)
               (define k (car (element-children el)))
               (layout-child! k unbounded) (place-child! k 0 0)
               (size (constraints-max-w c) (constraints-max-h c))))
  (define wide (leaf #:name 'wide #:w 500 #:h 20))
  (define left (overflowing wide))
  (define right (box #:name 'right (leaf #:name 'r)))
  (define sp (split-pane #:orientation 'horizontal #:position 100 left right))
  (define hl (make-headless sp #:width 300 #:height 100 #:theme light-theme))
  (check-eq? (element-boundary? left) #t "laid out tight")
  (reset!)
  (set-property! wide 'tint 1)                     ; it overflows the left pane
  (define damage (headless-frame! hl))
  (check-equal? (rect-w (element-bounds wide)) 500)
  (check-true (pair? damage))
  (for ([d (in-list damage)]) (check-true (inside? d (element-absolute-bounds left)) (format "~a" d)))
  (check-false (memq 'r painted) "the right pane is not painted"))

(test-case "a grid's auto row follows what is inside its child: measured loose, then held tight"
  (define inside (leaf #:name 'inside #:h 10))
  (define below (leaf #:name 'below #:grid-row 1))
  (define g (grid #:columns (list (fr 1)) #:rows (list auto auto) (box #:name 'cell inside) below))
  (define hl (make-headless (box #:name 'top #:align 'stretch g) #:width 200 #:height 200 #:theme light-theme))
  (check-equal? (rect-y (element-bounds below)) 10)
  (set-property! inside 'h 40)
  (headless-frame! hl)
  (check-equal? (rect-h (element-bounds (car (element-children g)))) 40 "the row grew")
  (check-equal? (rect-y (element-bounds below)) 40 "and the row below moved"))
