#lang racket/base
;; The scroll area's bar (rally #176): its thumb is dragged, and a press beside the thumb goes a view at a time
;; and goes on while it is held. The behaviour is paint-kit/scroll-bar.rkt's, which the text view shares
;; (rally-tests/rally-text-view-test.rkt drives it there). Headless.
(require rackunit racket/list
         "../rally/private/base/geom.rkt" "../rally/private/tree/element-author.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/runtime/root.rkt" "../rally/private/mechanisms/input.rkt" "../rally/private/controls/simple.rkt" "../rally/private/elements/scroll-area.rkt"
         "../rally/private/elements/text-field.rkt" "../rally/private/runtime/display-list.rkt" (only-in "../rally/private/tree/element.rkt" element-damage-bounds element-clip-rect) "../rally/private/theme/default.rkt" "../rally/private/host/headless.rkt")

;; A view 300 by 200 over n buttons, set in from the window's corner by pad, so that the area's own
;; coordinates are not the window's.
(define pad 7)
(define (setup [n 100])
  (define clicked '())
  (define kids (for/list ([i n]) (button (format "Button ~a" i) #:action (lambda () (set! clicked (cons i clicked))))))
  (define area (scroll-area #:grow 1 (apply column #:gap 2 kids)))
  (define hl (make-headless (column #:padding pad area) #:width (+ 300 (* 2 pad)) #:height (+ 200 (* 2 pad)) #:theme light-theme))
  (headless-frame! hl)
  (values hl area (lambda () clicked)))
;; the pointer, in the area's coordinates
(define (pointer! hl type x y) (root-pointer! (headless-root hl) type (+ x pad) (+ y pad)) (headless-frame! hl))
(define (content-height area) (size-h (element-size (car (element-children area)))))
(define (end area) (- (content-height area) 200))
;; the thumb as drawn: its top and bottom
(define (thumb area)
  ;; the one down the side: the other, along the bottom, is thumb-across
  (define op (for/first ([op (in-list (element-kept-display-list area))]
                         #:when (and (eq? (car op) 'fill-rounded-rect) (< (list-ref op 3) 190) (= (list-ref op 4) 4)))
               op))
  (and op (cons (list-ref op 3) (+ (list-ref op 3) (list-ref op 5)))))

(test-case "dragging the thumb scrolls, a little for a little, to the end and back, and lets go"
  (define-values (hl area clicked) (setup))
  (check-equal? (scroll-area-offset area) 0)
  (pointer! hl 'pointer-down 295 6)
  (define offsets
    (for/list ([y (in-range 6 240 6)])
      (pointer! hl 'pointer-move 295 y)
      (scroll-area-offset area)))
  (check-equal? offsets (sort offsets <))
  (check-true (> (length (remove-duplicates offsets)) 20) "each step of the pointer moves the content")
  (check-= (last offsets) (end area) 0 "past the bottom is the end")
  (check-true (<= (cdr (thumb area)) 200))
  (check-true (>= (cdr (thumb area)) 196) "the thumb is at the bottom")
  ;; half way: the thumb's middle follows the pointer, and the content is about half way
  (pointer! hl 'pointer-move 295 100)
  (check-= (scroll-area-offset area) (/ (end area) 2) (* 0.06 (end area)))
  (pointer! hl 'pointer-move 295 -50)
  (check-equal? (scroll-area-offset area) 0 "past the top is the start")
  (pointer! hl 'pointer-up 295 -50)
  (pointer! hl 'pointer-move 295 150)
  (check-equal? (scroll-area-offset area) 0 "let go, the pointer moves nothing")
  (check-equal? (clicked) '() "and no button was pressed"))

(test-case "the thumb is held where it was taken: a press in its middle and no move scrolls nothing"
  (define-values (hl area clicked) (setup))
  (scroll-area-scroll-to! area 500) (headless-frame! hl)
  (define t (thumb area))
  (define mid (/ (+ (car t) (cdr t)) 2))
  (pointer! hl 'pointer-down 295 mid)
  (pointer! hl 'pointer-move 295 mid)
  (check-= (scroll-area-offset area) 500 1)
  (pointer! hl 'pointer-move 295 (+ mid 10))
  (check-true (> (scroll-area-offset area) 500))
  (pointer! hl 'pointer-up 295 (+ mid 10))
  (check-false (root-next-deadline (headless-root hl))))

(test-case "a press beside the thumb goes a view, and on while it is held, until the thumb is there"
  (define-values (hl area clicked) (setup))
  (pointer! hl 'pointer-down 295 150)
  (define one (scroll-area-offset area))
  (check-true (< 100 one 200) "about a view, with a little kept in sight")
  ;; by when it is due, and not by the clock, which goes on while a busy machine does something else
  (root-tick! (headless-root hl) (sub1 (root-next-deadline (headless-root hl)))) (check-equal? (scroll-area-offset area) one "not yet")
  (headless-tick! hl 500) (check-true (> (scroll-area-offset area) one) "it repeats")
  (for ([i 100]) (headless-tick! hl (+ 600 (* i 60))))
  (define there (scroll-area-offset area))
  (check-false (root-next-deadline (headless-root hl)) "it stops when the thumb is under the pointer")
  (define t (thumb area))
  (check-true (<= (car t) 150 (cdr t)))
  (check-true (< there (end area)))
  (pointer! hl 'pointer-up 295 150)
  ;; above the thumb: one view back, and no more once it is let go
  (pointer! hl 'pointer-down 295 4) (pointer! hl 'pointer-up 295 4)
  (define back (scroll-area-offset area))
  (check-true (< back there))
  (headless-tick! hl 60000)
  (check-equal? (scroll-area-offset area) back "one view, when it is let go at once"))

(test-case "content that fits has no bar: a press at the edge is not the bar's"
  (define-values (hl area clicked) (setup 3))
  (check-false (thumb area))
  (pointer! hl 'pointer-down 295 100)
  (pointer! hl 'pointer-move 295 150)
  (pointer! hl 'pointer-up 295 150)
  (check-equal? (scroll-area-offset area) 0)
  (check-false (root-next-deadline (headless-root hl))))

(test-case "a press on the content is the content's, and the wheel still scrolls"
  (define-values (hl area clicked) (setup))
  (headless-click! hl (+ pad 40) (+ pad 10))
  (check-equal? (clicked) '(0))
  (root-pointer! (headless-root hl) 'wheel (+ pad 40) (+ pad 40) #:dy 3) (headless-frame! hl)
  (check-equal? (scroll-area-offset area) 48)
  ;; a trackpad moved slowly: a quarter of a pixel at a time
  (for ([i 40]) (root-pointer! (headless-root hl) 'wheel (+ pad 40) (+ pad 40) #:dy (/ 1/4 wheel-step)))
  (headless-frame! hl)
  (check-equal? (scroll-area-offset area) 58))

;; (#505)
(test-case "an area that shows all it has lets the wheel go on to the area around it, and one at its end keeps it"
  (define (offsets inner-height dy)
    (define inner (scroll-area #:height 60 (column #:height inner-height (button "In"))))
    (define outer (scroll-area #:grow 1 (column inner (column #:height 600))))
    (define hl (make-headless outer #:width 300 #:height 200 #:theme light-theme))
    (headless-frame! hl)
    (for ([d (in-list dy)]) (root-pointer! (headless-root hl) 'wheel 100 40 #:dy d) (headless-frame! hl))
    (list (scroll-area-offset inner) (scroll-area-offset outer)))
  (check-equal? (offsets 40 '(1)) (list 0 wheel-step))
  (check-equal? (offsets 100 '(1)) (list wheel-step 0))
  (check-equal? (offsets 100 '(50 1)) '(40 0) "at its end"))

(test-case "content a few pixels too tall: the thumb follows each step of the pointer, and what is on screen is what is drawn"
  ;; 5 px more than the view: the thumb has 20 px to travel, so most steps of the pointer move no content
  (define area (scroll-area #:grow 1 (column #:height 205 (button "One"))))
  (define hl (make-headless (column #:padding pad area) #:width (+ 300 (* 2 pad)) #:height (+ 200 (* 2 pad)) #:theme light-theme))
  (headless-frame! hl)
  (define over (end area))
  (check-= over 5 0)
  (pointer! hl 'pointer-down 295 4)
  (define-values (stale compared)
    (call-with-replay-check
     (lambda ()
       (define tops (for/list ([y (in-range 4 30)]) (pointer! hl 'pointer-move 295 y) (car (thumb area))))
       (check-equal? tops (sort tops <))
       (check-true (> (length (remove-duplicates tops)) (* 2 over)) "the thumb moved more often than the content could"))))
  (check-equal? stale '())
  (check-true (> compared 0))
  (check-equal? (scroll-area-offset area) 5)
  (pointer! hl 'pointer-up 295 30)
  (check-false (root-next-deadline (headless-root hl))))

(test-case "a hold does not outlive its press: when the pointer is lost, the thumb goes with the content again"
  (define-values (hl area clicked) (setup))
  (pointer! hl 'pointer-down 295 6)
  (pointer! hl 'pointer-move 295 60)
  (define held-at (scroll-area-offset area))
  (check-true (> held-at 0))
  (remove-state! area 'pressed)                 ; as when a popup takes the pointer: no pointer-up is heard
  (scroll-area-scroll-to! area 0) (headless-frame! hl)
  (check-= (car (thumb area)) 2 0.01 "at the top, with the content")
  (pointer! hl 'pointer-move 295 150)
  (check-equal? (scroll-area-offset area) 0 "and the pointer moves nothing"))

;; ---- keys, and scrolling sideways (rally #177) -------------------------------------------------------------

(define (key! hl k #:mods [mods '()]) (headless-key! hl k #:mods mods) (headless-frame! hl))

(test-case "Page Down, Page Up, End and Home scroll when nothing inside takes them"
  (define-values (hl area clicked) (setup))
  (headless-click! hl (+ pad 40) (+ pad 10))               ; the focus is on a button inside
  (key! hl 'page-down)
  (define one (scroll-area-offset area))
  (check-true (< 100 one 200))
  (key! hl 'page-down)
  (check-equal? (scroll-area-offset area) (* 2 one))
  (key! hl 'page-up)
  (check-equal? (scroll-area-offset area) one)
  (key! hl 'end)
  (check-= (scroll-area-offset area) (end area) 0)
  (key! hl 'home)
  (check-equal? (scroll-area-offset area) 0)
  (key! hl 'page-down #:mods '(control))
  (check-equal? (scroll-area-offset area) 0 "with a modifier the key is someone else's"))

(test-case "a key an element inside uses is its own; at its end an inner area lets the outer one have the key"
  (define field (text-field #:value "some text"))
  (define inner (scroll-area #:height 100 (apply column (for/list ([i 20]) (button (format "In ~a" i))))))
  (define outer (scroll-area #:grow 1 (apply column field inner (for/list ([i 40]) (button (format "Out ~a" i))))))
  (define hl (make-headless (column outer) #:width 300 #:height 200 #:theme light-theme))
  (define r (headless-root hl))
  (headless-frame! hl)
  (root-focus! r field) (headless-frame! hl)
  (key! hl 'end)
  (check-equal? (scroll-area-offset outer) 0 "End moved the caret, not the area")
  (root-focus! r (car (element-children (car (element-children inner))))) (headless-frame! hl)
  (key! hl 'page-down)
  (check-true (> (scroll-area-offset inner) 0))
  (check-equal? (scroll-area-offset outer) 0 "the inner area took it")
  (key! hl 'end) (key! hl 'page-down)
  (check-true (> (scroll-area-offset outer) 0) "at its end, the outer area has it"))

;; A view 300 by 200 over content 800 wide: rows of buttons side by side.
(define (wide-setup #:scroll [scroll 'both] #:rows [rows 40])
  (define clicked '())
  (define (b i j) (button (format "B~a.~a" i j) #:width 100 #:action (lambda () (set! clicked (cons (cons i j) clicked)))))
  (define content (apply column (for/list ([i rows]) (apply row (for/list ([j 8]) (b i j))))))
  (define area (scroll-area #:grow 1 #:scroll scroll content))
  (define hl (make-headless (column #:padding pad area) #:width (+ 300 (* 2 pad)) #:height (+ 200 (* 2 pad)) #:theme light-theme))
  (headless-frame! hl)
  (values hl area content (lambda () clicked)))
(define (thumb-across area)
  (for/first ([op (in-list (element-kept-display-list area))]
              #:when (and (eq? (car op) 'fill-rounded-rect) (>= (list-ref op 3) 190)))
    (cons (list-ref op 2) (+ (list-ref op 2) (list-ref op 4)))))

(test-case "an area scrolls up and down only unless asked: wide content is laid out at the view's width"
  (define-values (hl area content clicked) (wide-setup #:scroll 'vertical))
  (check-true (<= (size-w (element-size content)) 300))
  (check-false (thumb-across area))
  (root-pointer! (headless-root hl) 'wheel (+ pad 40) (+ pad 40) #:dx 3) (headless-frame! hl)
  (check-equal? (scroll-area-offset-x area) 0))

(test-case "scrolling both ways: the content keeps its width, with a bar along the bottom and one down the side"
  (define-values (hl area content clicked) (wide-setup))
  (check-true (>= (size-w (element-size content)) 800))
  (check-true (and (thumb area) (thumb-across area) #t))
  ;; the wheel, sideways
  (root-pointer! (headless-root hl) 'wheel (+ pad 40) (+ pad 40) #:dx 3) (headless-frame! hl)
  (check-equal? (scroll-area-offset-x area) 48)
  (check-equal? (scroll-area-offset area) 0)
  ;; the thumb along the bottom, to the end and back
  (define t (thumb-across area))
  (pointer! hl 'pointer-down (+ (car t) 3) 195)
  (define xs (for/list ([x (in-range (+ (car t) 3) 400 5)]) (pointer! hl 'pointer-move x 195) (scroll-area-offset-x area)))
  (check-equal? xs (sort xs <))
  (check-= (last xs) (- (size-w (element-size content)) 290) 0 "the end: the view is the area less the bar down the side")
  (pointer! hl 'pointer-move -100 195)
  (check-equal? (scroll-area-offset-x area) 0)
  (pointer! hl 'pointer-up -100 195)
  ;; beside the thumb: a view sideways
  (pointer! hl 'pointer-down 250 195) (pointer! hl 'pointer-up 250 195)
  (check-true (< 100 (scroll-area-offset-x area) 290))
  (check-equal? (scroll-area-offset area) 0)
  (check-false (root-next-deadline (headless-root hl)))
  ;; and to the end both ways shows the last of the content clear of both bars
  (scroll-area-scroll-to! area 1e9 1e9) (headless-frame! hl)
  (define cb (element-absolute-bounds content)) (define ab (element-absolute-bounds area))
  (check-= (rect-right cb) (- (rect-right ab) 10) 0)
  (check-= (rect-bottom cb) (- (rect-bottom ab) 10) 0))

(test-case "content under a bar is not there: it is not drawn, and a press on the bar is the bar's"
  (define-values (hl area content clicked) (wide-setup))
  (pointer! hl 'pointer-down 295 100) (pointer! hl 'pointer-up 295 100)   ; over a button's place, on the bar down the side
  (check-equal? (clicked) '())
  (check-true (> (scroll-area-offset area) 0))
  (pointer! hl 'pointer-down 295 195) (pointer! hl 'pointer-up 295 195)   ; the corner
  (check-equal? (clicked) '())
  (headless-click! hl (+ pad 40) (+ pad 10))
  (check-equal? (length (clicked)) 1 "a press in the view is the content's")
  ;; nothing of the content is damaged or drawn outside the view
  (define kid (car (element-children (car (element-children content)))))
  (define shown (element-damage-bounds kid))
  (check-true (<= (rect-right shown) (+ pad 290)))
  (check-true (<= (rect-bottom shown) (+ pad 190))))

(test-case "the focus moving to an element out of sight sideways scrolls it into view"
  (define-values (hl area content clicked) (wide-setup #:rows 3))
  (check-false (thumb area) "three rows fit")
  (define far (last (element-children (car (element-children content)))))
  (root-focus! (headless-root hl) far) (headless-frame! hl)
  (define fb (element-absolute-bounds far)) (define ab (element-absolute-bounds area))
  (check-true (> (scroll-area-offset-x area) 0))
  (check-true (<= (rect-right fb) (rect-right ab)))
  (check-true (>= (rect-x fb) (rect-x ab))))

(test-case "scrolling both ways over content that stretches: it has its own width, or the view's, never no end"
  (define long "A long line of text that goes on and on and on and on, for a good while longer than the view is wide")
  (define grows (button "Grows" #:grow 1))
  (define content (column (text long) (row (button "A") grows (button "B"))))
  (define area (scroll-area #:grow 1 #:scroll 'both content))
  (define hl (make-headless (column #:padding pad area) #:width (+ 300 (* 2 pad)) #:height (+ 200 (* 2 pad)) #:theme light-theme))
  (headless-frame! hl)
  (define w (size-w (element-size content)))
  (check-true (< 300 w 5000) (format "~a" w))
  (define t (thumb-across area))
  (check-true (and t #t))
  (pointer! hl 'pointer-down (+ (car t) 3) 195)
  (pointer! hl 'pointer-move 600 195)
  (pointer! hl 'pointer-up 600 195)
  (check-= (scroll-area-offset-x area) (- w 300) 0)
  ;; and narrow content is as wide as the view, so what grows in it fills the view
  (define small (row (button "A") (button "Grows" #:grow 1)))
  (define area2 (scroll-area #:grow 1 #:scroll 'both small))
  (define hl2 (make-headless (column area2) #:width 300 #:height 200 #:theme light-theme))
  (headless-frame! hl2)
  (check-= (size-w (element-size small)) 300 0)
  (check-false (thumb-across area2)))

(define (rtl-setup)
  (define-values (hl area content clicked) (wide-setup))
  (set-property! area 'direction 'rtl)
  (headless-frame! hl)
  (values hl area content clicked))

(test-case "right to left: the bar is down the left side, and the view starts at the content's right end (#182)"
  (define-values (hl area content clicked) (rtl-setup))
  (define ab (element-absolute-bounds area))
  (define (cb) (element-absolute-bounds content))
  (check-equal? (scroll-area-offset-x area) 0)
  (check-= (rect-right (cb)) (rect-right ab) 0 "the content's right end is at the view's")
  (define down (for/first ([op (in-list (element-kept-display-list area))] #:when (and (eq? (car op) 'fill-rounded-rect) (= (list-ref op 4) 4))) op))
  (check-true (< (list-ref down 2) 10))
  ;; the thumb along the bottom starts at the right, and goes left as the view goes on
  (define t (thumb-across area))
  (check-true (> (cdr t) 290))
  (pointer! hl 'pointer-down (- (cdr t) 5) 195)
  (define xs (for/list ([x (in-range (- (cdr t) 5) -60 -5)]) (pointer! hl 'pointer-move x 195) (scroll-area-offset-x area)))
  (check-equal? xs (sort xs <))
  (check-= (rect-x (cb)) (+ (rect-x ab) 10) 0 "the end: the content's left end is at the view's, beside the bar")
  (pointer! hl 'pointer-move 400 195)
  (check-equal? (scroll-area-offset-x area) 0)
  (pointer! hl 'pointer-up 400 195)
  ;; beside the thumb: a view on
  (pointer! hl 'pointer-down 40 195) (pointer! hl 'pointer-up 40 195)
  (check-true (< 100 (scroll-area-offset-x area) 290))
  (scroll-area-scroll-to! area 0 0) (headless-frame! hl)
  ;; the wheel moves what is seen the way it is turned
  (define x0 (rect-x (cb)))
  (root-pointer! (headless-root hl) 'wheel (+ pad 40) (+ pad 40) #:dx -3) (headless-frame! hl)
  (check-equal? (scroll-area-offset-x area) 48)
  (check-= (rect-x (cb)) (+ x0 48) 0)
  ;; the bar at the left is the bar's; the right edge is the content's
  (pointer! hl 'pointer-down 4 150) (pointer! hl 'pointer-up 4 150)
  (check-equal? (clicked) '())
  (check-true (> (scroll-area-offset area) 0))
  (define here (scroll-area-offset area))
  (pointer! hl 'pointer-down 297 150) (pointer! hl 'pointer-up 297 150)
  (check-equal? (scroll-area-offset area) here))

(test-case "right to left: the focus moving to an element out of sight sideways scrolls it into view"
  (define-values (hl area content clicked) (rtl-setup))
  (define near (first (element-children (car (element-children content)))))
  (define far (last (element-children (car (element-children content)))))
  (for ([el (list far near far)])
    (root-focus! (headless-root hl) el) (headless-frame! hl)
    (define fb (element-absolute-bounds el)) (define ab (element-absolute-bounds area))
    (check-true (<= (rect-right fb) (rect-right ab)))
    (check-true (>= (rect-x fb) (+ (rect-x ab) 10)))))

(test-case "an area at its end that grows shows the end of the content still, and no gap below it"
  (define-values (hl area _clicked) (setup))
  (scroll-area-scroll-to! area 1e9) (headless-frame! hl)
  (headless-resize! hl (+ 300 (* 2 pad)) (+ 400 (* 2 pad))) (headless-frame! hl)
  (check-= (scroll-area-offset area) (- (content-height area) 400) 0))

(test-case "fingers pull the content past its end, less than they move, and it is back when they let go (#384)"
  (define-values (hl area _clicked) (setup))
  (root-set-theme! (headless-root hl) (fluent-theme #:os 'macos)) (headless-frame! hl)
  (define kid (car (element-children area)))
  (define (top) (- (rect-y (element-absolute-bounds kid)) pad))
  (define (fingers! dy phase) (root-pointer! (headless-root hl) 'wheel (+ pad 40) (+ pad 40) #:dy dy #:phase phase) (headless-frame! hl))
  (fingers! 0 'began) (fingers! -4 'changed)
  (check-equal? (scroll-area-offset area) 0 "the offset stays at the end")
  (check-true (< 0 (top) 64))
  (define out (top))
  (fingers! -4 'changed)
  (check-true (< out (top) 128))
  (fingers! 9 'changed)
  (check-equal? (scroll-area-offset area) 16 "the way back undoes the pull first, and what is left of it scrolls")
  (check-equal? (top) -16)
  (fingers! -4 'changed) (check-true (> (top) 0))
  (fingers! 0 'ended)
  (check-equal? (top) 0 "at once, in a root with no clock")
  (fingers! -4 #f) (check-equal? (top) 0 "a notched wheel pulls nothing")
  (root-set-theme! (headless-root hl) (fluent-theme #:os 'macos #:reduced-motion? #t))
  (fingers! 0 'began) (fingers! -4 'changed) (check-equal? (top) 0)
  (root-set-theme! (headless-root hl) (fluent-theme #:os 'windows))
  (fingers! 0 'began) (fingers! -4 'changed) (check-equal? (top) 0))

(test-case "a scroll stays with the area it began on (#384)"
  (define inner (scroll-area #:height 100 (apply column (for/list ([i 50]) (button (format "Inner ~a" i))))))
  (define outer (scroll-area #:grow 1 (apply column (button "First") (button "Second") (button "Third") (button "Fourth") inner
                                             (for/list ([i 50]) (button (format "Outer ~a" i))))))
  (define hl (make-headless (column outer) #:width 300 #:height 200 #:theme light-theme))
  (headless-frame! hl)
  (define (fingers! dy phase) (root-pointer! (headless-root hl) 'wheel 40 10 #:dy dy #:phase phase) (headless-frame! hl))
  (fingers! 0 'began)
  (for ([_ 4]) (fingers! 3 'changed))
  (fingers! 0 'ended)
  (fingers! 3 'momentum)
  (check-equal? (scroll-area-offset inner) 0)
  (check-equal? (scroll-area-offset outer) (* 5 48)))

(test-case "an area smaller than its bars is laid out, painted and scrolled (#499)"
  (for* ([scroll '(vertical both)] [size '((4 . 60) (60 . 4) (3 . 3) (0 . 0) (10 . 10))])
    (define area (scroll-area #:scroll scroll #:width (car size) #:height (cdr size) (column (for/list ([i 20]) (button (format "A long button ~a" i))))))
    (define hl (make-headless (column #:align 'start area) #:width 200 #:height 100))
    (define view (element-clip-rect area))
    (check-true (and (>= (rect-w view) 0) (>= (rect-h view) 0)) (format "~a ~a" scroll size))
    (void (headless-picture hl))
    (scroll-area-scroll-to! area 1000 1000)
    (headless-frame! hl)
    (check-true (>= (scroll-area-offset area) 0))))
