#lang racket/base
;; Display lists (docs/DESIGN.md §6 "Drawing" and §10; rally #134, and #147's repaint half): an
;; element's painter is recorded and replayed while the element is clean. Read through the test-only
;; module runtime/display-list.rkt; pixels are compared only to show that a replay draws what the
;; painter drew.
(require rackunit "pixels.rkt" racket/class racket/list
         "../rally/private/drawing/font.rkt" "../rally/private/base/geom.rkt" "../rally/private/drawing/gfx.rkt" (submod "../rally/private/drawing/gfx.rkt" recording) "../rally/private/drawing/current-backend.rkt" (only-in "../rally/private/drawing/drawing-backend.rkt" drawing-backend-name) "../rally/private/tree/element.rkt" "../rally/private/runtime/display-list.rkt"
         "../rally/private/mechanisms/layout.rkt" "../rally/private/runtime/root.rkt" "../rally/private/drawing/theme.rkt" "../rally/private/paint-kit/base.rkt" "../rally/private/controls/simple.rkt"
         "../rally/private/elements/text-field.rkt" "../rally/private/elements/scroll-area.rkt"
         "../rally/private/theme/default.rkt" "../rally/private/host/headless.rkt" "../rally/private/drawing/text-layout.rkt" (only-in "../rally/private/drawing/look.rkt" draw-label!))

(define ran '())                       ; the names of the elements whose painter ran, newest first
(define (reset!) (set! ran '()))
(define-element swatch
  #:properties (properties [name 'swatch] [w 20 measure] [h 20 measure] [color "red" paint])
  #:intrinsic (lambda (el) (size (property el 'w) (property el 'h)))
  #:paint (lambda (el g w h)
            (set! ran (cons (property el 'name) ran))
            (fill-rect! g (property el 'color) 0 0 w h)))
(define-element panel
  #:properties (properties [name 'panel] [orientation 'vertical measure] [gap 0 measure] [padding 0 measure]
                           [align 'start measure] [color "white" paint])
  #:intrinsic (element-type-intrinsic stack-type)
  #:layout (element-type-layout stack-type)
  #:paint (lambda (el g w h)
            (set! ran (cons (property el 'name) ran))
            (fill-rect! g (property el 'color) 0 0 w h)))

(define (pixels hl)
  (define bm (window-picture hl))
  (define w (image-width bm)) (define h (image-height bm))
  (define bs (make-bytes (* 4 w h)))
  (get-argb-pixels bm 0 0 w h bs)
  bs)

(test-case "a recording surface keeps what it is asked to draw, nested as it was drawn"
  (define g (recording-gfx (measure-gfx)))
  (fill-rect! g "red" 0 0 10 10)
  (check-equal? (call-with-translation g 5 6 (lambda () (stroke-line! g "blue" 1 0 0 3 3) 'done)) 'done
                "the thunk's value comes back")
  (call-with-clip g 0 0 4 4 (lambda () (call-with-translation g 1 1 (lambda () (fill-rect! g "green" 0 0 1 1)))))
  (check-equal? (recorded g)
                (list (vector 'fill-rect "red" 0 0 10 10)
                      (vector 'translate 5 6 (list (vector 'stroke-line "blue" 1 0 0 3 3)))
                      (vector 'clip 0 0 4 4 (list (vector 'translate 1 1 (list (vector 'fill-rect "green" 0 0 1 1))))))))

(test-case "a replay draws the pixels the calls draw"
  (define (draw! g)
    (fill-rect! g "white" 0 0 40 40)
    (call-with-clip g 5 5 20 20
                    (lambda ()
                      (call-with-translation g 3 3 (lambda () (fill-rounded-rect! g "navy" 0 0 30 30 4)))
                      (draw-label! g "Ag" 6 6 (theme-font light-theme) "red")))
    (stroke-rect! g "green" 2 30 30 8 8))
  (define (shot paint!)
    (define img (make-image 40 40 #:opaque? #t))
    (paint! (image-gfx img))
    (define bs (make-bytes (* 4 40 40)))
    (get-argb-pixels img 0 0 40 40 bs)
    bs)
  (define direct (shot draw!))
  (define replayed
    (shot (lambda (g) (define r (recording-gfx g)) (draw! r) (draw-list! g (recorded r) 0 0))))
  (check-equal? replayed direct))

(test-case "what an element draws, as text"
  (define b (button "Save"))
  (define hl (make-headless (column #:padding 8 b) #:theme light-theme))
  (define ops (element-display-list (car (element-children b))))    ; the label
  (check-equal? (map car ops) '(text))
  (check-equal? (car (caaadr (car ops))) "Save" "a text layout of one run, the label's text")
  (check-not-false (memq 'fill-rounded-rect (map car (element-display-list b))) "the button's box"))

(test-case "a clean element is replayed: damage over it runs no painter, and the pixels are the same"
  (define a (swatch #:name 'a)) (define b (swatch #:name 'b #:color "blue"))
  (define top (panel #:name 'top a b))
  (define hl (make-headless top #:width 100 #:height 100 #:theme light-theme))
  (check-equal? (sort ran symbol<?) '(a b top) "each ran once, in the first frame")
  (define first-pixels (bytes-copy (pixels hl)))
  (reset!)
  (headless-paint-all! hl)                      ; the whole window is damaged; nothing changed
  (check-equal? ran '() "no painter ran")
  (check-equal? (pixels hl) first-pixels "and the replay drew the same pixels")
  (check-true (element-replayed? a)))

(test-case "a change runs the painter of what changed, and of nothing over or beside it"
  (define a (swatch #:name 'a)) (define b (swatch #:name 'b #:color "blue"))
  (define top (panel #:name 'top (panel #:name 'mid a) b))
  (define hl (make-headless top #:width 100 #:height 100 #:theme light-theme))
  (reset!)
  (set-property! a 'color "green")
  (headless-frame! hl)
  (check-equal? ran '(a) "its ancestors lie under the damage and are replayed")
  (define probe (make-bytes 4))
  (get-argb-pixels (window-picture hl) 5 5 1 1 probe)
  (check-equal? (bytes->list probe) '(255 0 255 0) "and the change shows"))

(test-case "an element under one whose painter ran is painted again: it may draw by what is above it"
  (define a (swatch #:name 'a))
  (define mid (panel #:name 'mid a))
  (define top (panel #:name 'top mid (swatch #:name 'b)))
  (define hl (make-headless top #:width 100 #:height 100 #:theme light-theme))
  (reset!)
  (set-property! mid 'color "yellow")
  (headless-frame! hl)
  (check-equal? (sort ran symbol<?) '(a mid) "the subtree, not its neighbour or its parent")
  (reset!)
  (headless-paint-all! hl)
  (check-equal? ran '() "and then all of it is replayed"))

(test-case "a button's label follows the button: disabled, its recorded colour changes"
  (define b (button "Save"))
  (define hl (make-headless (column #:padding 8 b) #:theme light-theme))
  (define label (car (element-children b)))
  (define before (element-display-list label))
  (set-property! b 'enabled? #f)
  (headless-frame! hl)
  (check-not-equal? (element-display-list label) before)
  (check-true (element-replayed? label) "painted again in that frame, so the next paint replays it"))

;; Marking costs what it tells the root, so a mark that is there already is not told again.
(test-case "a button changed several times before it is painted marks its label once"
  (define b (button "Save"))
  (define label (car (element-children b)))
  (define told '())
  (define nothing (lambda _ (void)))
  (define hl (make-headless b #:theme light-theme))   ; painted, so nothing is marked
  (set-element-host! b (tree-host (lambda (el kinds) (set! told (cons el told))) nothing nothing nothing nothing nothing (lambda () (hasheq))
                                  nothing nothing nothing nothing nothing nothing))
  (for ([_ 3]) (invalidate! b '(paint)))
  (check-equal? (count (lambda (el) (eq? el b)) told) 3)
  (check-equal? (count (lambda (el) (eq? el label)) told) 1))

(test-case "a label marked before it was out of sight has its button's look when it comes back, in another theme too"
  (define b (button "Save"))
  (define label (car (element-children b)))
  (define area (scroll-area #:grow 1 (column b (swatch #:h 1000))))
  (define hl (make-headless (column #:align 'stretch area) #:width 120 #:height 120 #:theme light-theme))
  ;; what the label of such a button draws that was never anything else
  (define (afresh enabled? theme)
    (define other (button "Save" #:enabled? enabled?))
    (make-headless (column other) #:width 120 #:height 120 #:theme theme)
    (element-kept-display-list (car (element-children other))))
  (define-values (stale compared)
    (call-with-replay-check
     (lambda ()
       (define (look! enabled? theme)
         (set-property! b 'enabled? enabled?)
         (root-set-theme! (headless-root hl) theme))
       (define (scrolled! y) (scroll-area-scroll-to! area y) (headless-frame! hl))
       ;; twice in one frame, and then with frames while it is out of sight
       (look! #f light-theme) (set-property! b 'enabled? #t) (set-property! b 'enabled? #f) (headless-frame! hl)
       (check-equal? (element-kept-display-list label) (afresh #f light-theme))
       (for ([enabled? '(#t #f #t)] [theme (list light-theme dark-theme dark-theme)])
         (scrolled! 500)
         (look! (not enabled?) light-theme) (headless-frame! hl)
         (look! enabled? theme) (headless-frame! hl)
         (scrolled! 0)
         (check-equal? (element-kept-display-list label) (afresh enabled? theme) (format "enabled ~a" enabled?))))))
  (check-equal? stale '())
  (check-true (> compared 0)))

(test-case "an element whose layout ran is painted again when it is next painted: a scroll area's thumb"
  (define rows (for/list ([i 3]) (swatch #:name 'row #:w 60 #:h 20)))
  (define content (apply panel #:name 'content rows))
  (define area (scroll-area #:grow 1 content))
  (define hl (make-headless (panel #:name 'top #:align 'stretch
                                   (panel #:name 'pane #:width 100 #:height 100 #:align 'stretch area))
                            #:width 120 #:height 120 #:theme light-theme))
  (define before (element-display-list area))
  (check-equal? before '() "everything fits: no scroll bar")
  (append-child! content (swatch #:name 'row #:w 60 #:h 200))
  (headless-frame! hl)
  (check-false (null? (element-display-list area)) "the content outgrew the view: a thumb")
  ;; and that is what is on the screen: the area's own recording was made again
  (headless-paint-all! hl)
  (check-true (element-replayed? area)))

(test-case "a keystroke in a field inside a fixed-size pane runs no painter outside the pane (#147)"
  (define f (text-field "abc"))
  (define pane (panel #:name 'pane #:width 200 #:height 100 #:clip-children? #t (panel #:name 'inner f)))
  (define top (panel #:name 'top
                     (panel #:name 'row #:orientation 'horizontal pane
                            (panel #:name 'beside (swatch #:name 'other)))))
  (define hl (make-headless top #:width 400 #:height 200 #:theme light-theme))
  (root-focus! (headless-root hl) f)
  (headless-frame! hl)
  (reset!)
  (headless-key! hl #\d)
  (headless-frame! hl)
  (check-equal? (text-field-value f) "abcd")
  (check-equal? (filter (lambda (n) (memq n '(top row beside other))) ran) '()
                "the pane's ancestors and neighbours are replayed, not painted"))

(define (stale-in thunk) (let-values ([(stale compared) (call-with-replay-check thunk)]) stale))
(test-case "the replay check finds a painter whose source changed and told nobody, and passes one that told"
  (define shade (box "red"))
  (define-element careless
    #:intrinsic (lambda (el) (size 20 20))
    #:paint (lambda (el g w h) (fill-rect! g (unbox shade) 0 0 w h)))
  (define el (careless))
  (define hl (make-headless el #:width 40 #:height 40 #:theme light-theme))
  (headless-frame! hl)
  (check-equal? (element-kept-display-list el) (element-display-list el))
  (check-equal? (stale-in (lambda () (headless-paint-all! hl))) '() "nothing changed")
  (set-box! shade "blue")
  (define stale (stale-in (lambda () (headless-frame! hl))))   ; no damage: the check looks at the whole window
  (check-equal? (map car stale) (list el))
  (check-equal? (cadr (car stale)) '((fill-rect "red" 0.0 0.0 40.0 40.0)) "what is replayed")
  (check-equal? (caddr (car stale)) '((fill-rect "blue" 0.0 0.0 40.0 40.0)) "what the painter draws now")
  (invalidate! el '(paint))
  (check-equal? (stale-in (lambda () (headless-frame! hl))) '()))

(test-case "a text layout is one operation of its list, and a replay draws its pixels"
  (define font (theme-font light-theme))
  (define l (lay-out-text (list (styled-run "Agj" font "black"))))
  (define-element words
    #:intrinsic (lambda (el) (size 60 30))
    #:paint (lambda (el g w h) (fill-rect! g "white" 0 0 w h) (draw-text-layout! g l 4 3)))
  (define el (words))
  (define hl (make-headless el #:width 60 #:height 30 #:theme light-theme))
  (headless-frame! hl)
  (check-equal? (element-kept-display-list el) `((fill-rect "white" 0 0 60 30) (text ((("Agj" ,(list 'font (car (font-families font)) (font-size font) (font-weight font)) #f)) #f auto 0 #f ,(drawing-backend-name (current-drawing-backend))) #f 4 3 "#000000")))
  (define first-pixels (pixels hl))
  (check-true (for/or ([b (in-bytes first-pixels)]) (< b 100)) "the text was drawn")
  (headless-paint-all! hl)
  (check-true (element-replayed? el))
  (check-equal? (pixels hl) first-pixels))

(test-case "an element whose layout ran at the size it had records again, and what is inside it is replayed"
  (define a (swatch #:name 'a)) (define b (swatch #:name 'b #:color "blue"))
  (define top (panel #:name 'top a b))
  (define hl (make-headless top #:width 100 #:height 100 #:theme light-theme))
  (reset!)
  (set-property! a 'h 30)            ; top lays out again at the window's size; b moves down
  (headless-frame! hl)
  (check-equal? (sort ran symbol<?) '(a top) "b is drawn at its new place from its list")
  (check-= (rect-y (element-bounds b)) 30 0)
  (check-true (element-replayed? top))
  (define probe (make-bytes 4))
  (get-argb-pixels (window-picture hl) 5 35 1 1 probe)
  (check-equal? (bytes->list probe) '(255 0 0 255) "b's pixels are where b is now"))
