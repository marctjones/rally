#lang racket/base
;; The split view (rally #1017), headless: how panes share the room, what a divider takes from which, collapse, double clicks (#514),
;; sizes that go through a signal, the keyboard and what assistive technology reads.
(require rackunit "pixels.rkt" racket/list
         "../rally/private/base/geom.rkt" "../rally/private/tree/element-author.rkt" "../rally/private/tree/signal.rkt"
         "../rally/private/runtime/root.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/mechanisms/accessibility.rkt" "../rally/private/mechanisms/split-sizes.rkt"
         "../rally/private/elements/split-view.rkt" "../rally/private/elements/split-pane.rkt" "../rally/private/elements/text.rkt" "../rally/private/elements/text-field.rkt"
         "../rally/private/host/headless.rkt" "../rally/private/theme/default.rkt")

(define grip 7)
;; 1014 wide holds three panes and their two dividers with 1000 points between them.
(define (show . panes) (define s (apply split-view panes)) (show* s))
(define (show* s #:width [w (+ 1000 (* 2 grip))] #:height [h 200])
  (define hl (make-headless s #:width w #:height h #:theme light-theme))
  (headless-frame! hl)
  (values s hl))
(define (side #:min [low 100] #:collapsed? [collapsed? #f]) (split-item (text "Side") #:id 'side #:name "Side" #:size 200 #:min low #:max 400 #:collapsible? #t #:collapsed? collapsed?))
(define (middle-pane) (split-item (text "Middle") #:id 'middle #:name "Middle" #:min 100))
(define (last-pane) (split-item (text "Last") #:id 'last #:min 100))
(define (points s) (map (lambda (id) (split-view-points s id)) '(side middle last)))
(define (divider s i) (list-ref (split-view-dividers s) i))
(define (center el) (define b (element-absolute-bounds el)) (values (+ (rect-x b) (/ (rect-w b) 2)) (+ (rect-y b) (/ (rect-h b) 2))))
(define (hold! hl s i) (define-values (x y) (center (divider s i))) (headless-move! hl x y) (headless-down! hl x y) (values x y))
(define (drag! hl s i by)
  (define-values (x y) (hold! hl s i))
  (headless-move! hl (+ x (quotient by 2)) y) (headless-frame! hl) (headless-move! hl (+ x by) y) (headless-up! hl (+ x by) y) (headless-frame! hl))
(define (double-click! hl s i)
  (define-values (x y) (center (divider s i)))
  (for ([n '(1 2)]) (headless-down! hl x y #:clicks n) (headless-up! hl x y))
  (headless-frame! hl))
(define (key! hl k . mods) (headless-key! hl k #:mods mods) (headless-frame! hl))
(define (focus! hl el) (root-focus! (headless-root hl) el))

(test-case "panes have their sizes, share the rest, and tile the view with their dividers"
  (define a (side)) (define b (middle-pane)) (define c (last-pane))
  (define-values (s hl) (show a b c))
  (check-equal? (points s) '(200 400 400))
  (check-equal? (map (lambda (el) (list (rect-x (element-bounds el)) (rect-w (element-bounds el)))) (element-children s))
                '((0 200) (200 7) (207 400) (607 7) (614 400)))
  (define-values (s2 hl2) (show* (split-view (text "a") (text "b") (split-item (text "c") #:size (fr 2)) #:orientation 'vertical) #:width 90 #:height 414))
  (check-equal? (map (lambda (el) (rect-h (element-bounds el))) (filter (lambda (el) (not (memq el (split-view-dividers s2)))) (element-children s2))) '(100 100 200)
                "a pane that is no split-item shares"))

(test-case "a drag moves the divider's two neighbours, and pushes the next only from the minimum"
  (define-values (s hl) (show (side) (middle-pane) (last-pane)))
  (drag! hl s 1 50) (check-equal? (points s) '(200 450 350))
  (drag! hl s 1 -400) (check-equal? (points s) '(150 100 750) "the middle has its minimum, and the side gives")
  (drag! hl s 0 600) (check-equal? (points s) '(400 100 500) "no further than its maximum")
  ;; what was pushed comes back within the same drag
  (define before (points s))
  (define-values (x y) (hold! hl s 1))
  (headless-move! hl (- x 150) y) (headless-frame! hl) (check-equal? (points s) '(250 100 650))
  (headless-move! hl x y) (headless-frame! hl) (check-equal? (points s) before)
  (headless-up! hl x y)
  (headless-move! hl 500 100) (check-equal? (points s) before "released, it follows no more"))

(test-case "a collapsible pane holds its minimum, collapses below half of it, and comes back as it was"
  (define heard '())
  (define s0 (split-view (side) (middle-pane) (last-pane) #:on-collapse (lambda (id c?) (set! heard (cons (list id c?) heard)))))
  (define-values (s hl) (show* s0))
  (drag! hl s 0 -140) (check-equal? (points s) '(100 500 400)) (check-equal? heard '())
  (drag! hl s 0 100) (check-equal? (points s) '(200 400 400))
  (drag! hl s 0 -160) (check-equal? (points s) '(0 600 400)) (check-equal? heard '((side #t)))
  (check-equal? (length (split-view-dividers s)) 2 "its divider stays")
  (drag! hl s 0 40) (check-equal? (points s) '(0 600 400) "not yet half")
  (drag! hl s 0 60) (check-equal? (points s) '(100 500 400) "its minimum at once") (check-equal? (car heard) '(side #f))
  (drag! hl s 0 100)
  (focus! hl (divider s 0))
  (key! hl 'enter) (check-equal? (points s) '(0 500 500)) (check-equal? (car heard) '(side #t))
  (key! hl 'enter) (check-equal? (points s) '(200 400 400)) (check-equal? (car heard) '(side #f))
  (focus! hl (divider s 1))
  (key! hl 'enter) (check-equal? (points s) '(200 400 400) "neither side of this one collapses"))

(test-case "whether a pane has collapsed may be the program's"
  (define hidden? (signal #f))
  (define-values (s hl) (show (side #:collapsed? hidden?) (middle-pane) (last-pane)))
  (signal-set! hidden? #t) (headless-frame! hl)
  (check-equal? (car (points s)) 0)
  (signal-set! hidden? #f) (headless-frame! hl)
  (check-equal? (car (points s)) 200)
  (focus! hl (divider s 0)) (key! hl 'enter)
  (check-equal? (car (points s)) 200 "asked, and not told to"))

(test-case "a double click gives a declared size back, or both the same room, as one change (#514)"
  (define heard 0)
  (define-values (s hl) (show* (split-view (side) (middle-pane) (last-pane) #:on-change (lambda (v) (set! heard (add1 heard))))))
  (drag! hl s 1 173) (drag! hl s 0 61)
  (check-equal? (points s) '(261 512 227))
  (set! heard 0)
  (double-click! hl s 1) (check-equal? (points s) '(261 369 370)) (check-equal? heard 1)
  (double-click! hl s 0) (check-equal? (points s) '(200 430 370)) (check-equal? heard 2)
  (define-values (p hl2) (show* (split-pane (text "a") (text "b") #:position 120) #:width 500))
  (define-values (x y) (center (divider p 0)))
  (headless-move! hl2 x y) (headless-down! hl2 x y) (headless-move! hl2 (+ x 80) y) (headless-up! hl2 (+ x 80) y) (headless-frame! hl2)
  (check-equal? (split-pane-position p) 200)
  (double-click! hl2 p 0)
  (check-equal? (split-pane-position p) 120 "a split-pane's is the position it was made with"))

(test-case "the sizes go through a signal, and are the program's"
  (define sizes (signal (hash 'side 250))) (define heard #f)
  (define-values (s hl) (show* (split-view (side) (middle-pane) (last-pane) #:value sizes #:on-change (lambda (v) (set! heard v)))))
  (check-equal? (points s) '(250 375 375))
  (drag! hl s 0 50)
  (check-equal? (points s) '(250 375 375) "reported and not kept")
  (check-equal? (hash-ref heard 'side) 300)
  (signal-set! sizes heard) (headless-frame! hl)
  (define now (points s))
  (check-equal? now '(300 325 375))
  ;; stored and given to another
  (define-values (t hl2) (show* (split-view (side) (middle-pane) (last-pane) #:value heard)))
  (check-equal? (points t) now)
  (check-equal? (split-view-value t) heard)
  ;; the shares are shares still
  (headless-resize! hl2 (+ 2 (* 2 1000) (* 2 grip)) 200) (headless-frame! hl2)
  (check-equal? (car (points t)) 300)
  (check-true (< (abs (- (/ (cadr (points t)) (caddr (points t))) 325/375)) 1/100)))

(test-case "a window that is too small takes from the last first, and gives all back"
  (define-values (s hl) (show (split-item (text "a") #:id 'side #:size 300 #:min 100) (middle-pane) (last-pane)))
  (headless-resize! hl (+ 350 (* 2 grip)) 200) (headless-frame! hl)
  (check-equal? (points s) '(150 100 100))
  (headless-resize! hl (+ 90 (* 2 grip)) 200) (headless-frame! hl)
  (check-equal? (apply + (points s)) 90)
  (headless-resize! hl (+ 1000 (* 2 grip)) 200) (headless-frame! hl)
  (check-equal? (points s) '(300 350 350)))

(test-case "a pane that is not visible takes no room and has no divider"
  (define shown? (signal #t))
  (define-values (s hl) (show (side) (split-item (text "m") #:id 'middle #:visible? shown?) (last-pane)))
  (signal-set! shown? #f) (headless-frame! hl)
  (check-equal? (points s) '(200 0 807))
  (check-equal? (length (split-view-dividers s)) 1)
  (signal-set! shown? #t) (headless-frame! hl)
  (check-equal? (points s) '(200 400 400)))

(test-case "the keyboard: each divider is a stop, with steps of 16 and 1, and its limits"
  (define-values (s hl) (show (side) (middle-pane) (last-pane)))
  (define r (headless-root hl))
  (key! hl 'tab) (check-eq? (root-focused r) (divider s 0))
  (key! hl 'tab) (check-eq? (root-focused r) (divider s 1))
  (key! hl 'left) (check-equal? (points s) '(200 384 416))
  (key! hl 'right 'shift) (check-equal? (points s) '(200 385 415))
  (key! hl 'home) (check-equal? (points s) '(200 100 700))
  (key! hl 'end) (check-equal? (points s) '(200 700 100))
  (check-eq? (root-focused r) (divider s 1))
  ;; right to left the first pane is at the right, and Left makes it wider
  (define-values (t hl2) (show* (split-view (side) (middle-pane) (last-pane) #:direction 'rtl)))
  (focus! hl2 (divider t 0)) (key! hl2 'left) (check-equal? (points t) '(216 384 400))
  (check-equal? (rect-right (element-bounds (car (element-children t)))) 1014)
  (drag! hl2 t 0 16) (check-equal? (car (points t)) 200))

(test-case "assistive technology reads what a divider is between, its value and its limits"
  (define-values (s hl) (show (side) (middle-pane) (last-pane)))
  (define (nodes) (let loop ([ns (accessibility-nodes s)]) (append-map (lambda (n) (cons n (loop (accessibility-node-children n)))) ns)))
  (define (splitters) (filter (lambda (n) (eq? (accessibility-node-role n) 'splitter)) (nodes)))
  (check-equal? (map accessibility-node-name (splitters)) '("Side, Middle" "Middle"))
  (define first-one (car (splitters)))
  (check-equal? (accessibility-node-value first-one) 200)
  (check-equal? (accessibility-node-extras first-one) '((min . 100) (max . 400)))
  (define ((act name) [arg #f]) ((hash-ref (accessibility-node-actions (car (splitters))) name) arg) (headless-frame! hl))
  ((act 'set-value) 260) (check-equal? (points s) '(260 340 400))
  ((act 'collapse)) (check-equal? (car (points s)) 0)
  (check-equal? (accessibility-node-value (car (splitters))) 0)
  ((act 'expand)) (check-equal? (car (points s)) 260))

(test-case "a pane keeps what is in it when the view is built again"
  (define (made wide) (inputs split-view-type (inputs split-item-type #:id 'a #:size wide (inputs text-field-type "")) (inputs split-item-type #:id 'b (inputs text-field-type ""))))
  (define s (inputs->element (made 200)))
  (define-values (_ hl) (show* s))
  (define fields (filter text-field? (element-descendants s)))
  (update-element! s (made 300)) (headless-frame! hl)
  (check-equal? (split-view-points s 'a) 300)
  (check-true (andmap eq? fields (filter text-field? (element-descendants s)))))

(test-case "two panes with one id are refused"
  (check-exn #rx"two panes have one id" (lambda () (show (split-item (text "a") #:id 'x) (split-item (text "b") #:id 'x)))))

(test-case "whatever the panes and wherever a divider goes, the points fill the room"
  (for ([seed (in-range 300)])
    (random-seed seed)
    (define n (+ 2 (random 3)))
    (define panes
      (for/list ([i n])
        (define low (random 100))
        (define may? (zero? (random 2)))
        (pane i (if (zero? (random 2)) (random 400) (fr (add1 (random 3)))) low (if (zero? (random 3)) (+ low (random 300)) +inf.0) may? (and may? (zero? (random 3))))))
    (define room (random 1500))
    (define points (share-room panes room))
    (define i (random (sub1 n)))
    (unless (andmap pane-collapsed? panes)
      (define moved (move-divider panes points i (- (random 1000) 500)))
      (define-values (lo hi) (divider-range panes points i))
      (with-check-info (['panes panes] ['room room])
        (check-equal? (apply + points) room)
        (check-equal? (apply + moved) room)
        (check-equal? (apply + (share-room (panes-with panes moved) room)) room)
        (check-true (<= 0 lo (list-ref points i) hi))))))
