#lang racket/base
;; Dock layouts, edits and geometry (rally #124), pure: examples of each edit, and property tests
;; (rackcheck) over generated layouts and edits.
(require rackunit rackcheck racket/list racket/match
         "../rally/private/base/geom.rkt" (except-in "../rally/private/mechanisms/dock-layout.rkt" dock-tabs dock-split) (only-in (submod "../rally/private/mechanisms/dock-layout.rkt" checked) dock-tabs dock-split) "../rally/private/mechanisms/dock-geometry.rkt")

(define two (dock-layout (dock-split 'horizontal (list (dock-tabs '(a b)) (dock-tabs '(c))) '(2 1))
                         (dock-side 'start (dock-tabs '(files)) #:size 200)
                         (dock-side 'bottom (dock-tabs '(find)) #:open? #f)))
(define (center l) (dock-layout-center l))

(test-case "a layout that cannot be is refused where it is made"
  (check-exn #rx"in the group twice" (lambda () (dock-tabs '(a a))))
  (check-exn #rx"not in the group" (lambda () (dock-tabs '(a) 'b)))
  (check-exn #rx"two or more children" (lambda () (dock-split 'vertical (list (dock-tabs '(a))))))
  (check-exn #rx"one weight for each" (lambda () (dock-split 'vertical (list (dock-tabs '(a)) (dock-tabs '(b))) '(1))))
  (check-exn #rx"in the layout twice" (lambda () (dock-layout (dock-tabs '(a)) (dock-side 'end (dock-tabs '(a))))))
  (check-exn #rx"two side panels" (lambda () (dock-layout (dock-tabs '()) (dock-side 'end (dock-tabs '(a))) (dock-side 'end (dock-tabs '(b))))))
  (check-exn exn:fail:contract? (lambda () (dock-tabs '(#f)))))

(test-case "reading: panes, paths and nodes"
  (check-equal? (dock-panes two) '(a b c files find))
  (check-equal? (dock-find two 'c) '(center 1))
  (check-equal? (dock-find two 'files) '(start))
  (check-false (dock-find two 'nowhere))
  (check-equal? (dock-node-at two '(center 0)) (dock-tabs '(a b)))
  (check-false (dock-node-at two '(center 0 0)))
  (check-false (dock-node-at two '(end)))
  (check-equal? (dock-first-group two 'center) '(center 0))
  (check-true (dock-selected? two 'a))
  (check-false (dock-selected? two 'b)))

(test-case "select, and a pane of a closed side panel opens it"
  (check-true (dock-selected? (dock-apply two (dock-select-edit 'b)) 'b))
  (check-true (dock-side-open? (dock-side-of (dock-apply two (dock-select-edit 'find)) 'bottom))))

(test-case "close: the neighbour is selected, an empty group goes, a split of one becomes it"
  (check-equal? (center (dock-apply two (dock-close-edit 'a)))
                (dock-split 'horizontal (list (dock-tabs '(b)) (dock-tabs '(c))) '(2 1)))
  (check-equal? (center (dock-apply two (dock-close-edit 'c))) (dock-tabs '(a b)))
  (check-equal? (dock-side-content (dock-side-of (dock-apply two (dock-close-edit 'files)) 'start)) (dock-tabs '())
                "a side panel stays, empty, at its size")
  (define abc (dock-layout (dock-tabs '(a b c) 'c)))
  (check-equal? (center (dock-apply abc (dock-close-edit 'c))) (dock-tabs '(a b) 'b))
  (check-equal? (center (dock-apply (dock-layout (dock-tabs '(a b c) 'b)) (dock-close-edit 'b))) (dock-tabs '(a c) 'c))
  (check-equal? (center (dock-apply (dock-layout (dock-tabs '(a b c) 'b)) (dock-close-edit 'a))) (dock-tabs '(b c) 'b)))

(test-case "move: along a strip, to another group, to a side panel"
  (check-equal? (center (dock-apply (dock-layout (dock-tabs '(a b c))) (dock-move-tab-edit 'a '(center) 1)))
                (dock-tabs '(b a c) 'a) "the index counts the other tabs")
  (check-equal? (center (dock-apply two (dock-move-tab-edit 'c '(center 0) 1))) (dock-tabs '(a c b) 'c))
  (define moved (dock-apply two (dock-move-tab-edit 'b '(bottom) 9)))
  (check-equal? (dock-side-of moved 'bottom) (dock-side 'bottom (dock-tabs '(find b) 'b) #:open? #t)))

(test-case "split: a new group beside, sharing the group's room; one axis is one split"
  (check-equal? (center (dock-apply (dock-layout (dock-tabs '(a b))) (dock-split-edit 'b '(center) 'top)))
                (dock-split 'vertical (list (dock-tabs '(b)) (dock-tabs '(a)))))
  (check-equal? (center (dock-apply two (dock-split-edit 'b '(center 0) 'end)))
                (dock-split 'horizontal (list (dock-tabs '(a)) (dock-tabs '(b)) (dock-tabs '(c))) '(1 1 1)))
  (check-equal? (dock-apply two (dock-split-edit 'c '(center 1) 'start)) two "a group of one cannot leave itself")
  (check-equal? (center (dock-apply two (dock-split-edit 'c '(center) 'bottom)))
                (dock-split 'vertical (list (dock-tabs '(a b)) (dock-tabs '(c))))
                "a split takes a new neighbour as a group does"))

(test-case "resize"
  (check-equal? (dock-split-weights (center (dock-apply two (dock-resize-edit '(center) '(1 3))))) '(1 3))
  (check-equal? (dock-side-size (dock-side-of (dock-apply two (dock-resize-side-edit 'start 120)) 'start)) 120))

(test-case "a stale edit changes nothing"
  (for ([e (list (dock-close-edit 'x) (dock-select-edit 'x) (dock-move-tab-edit 'x '(center 0) 0) (dock-move-tab-edit 'a '(center) 0)
                 (dock-move-tab-edit 'x '(end) 0) (dock-move-tab-edit 'a '(end 0) 0) (dock-split-edit 'a '(center 5) 'top) (dock-resize-edit '(center) '(1 1 1))
                 (dock-resize-edit '(center 0) '(1 1)) (dock-resize-side-edit 'end 10))])
    (check-equal? (dock-apply two e) two (format "~a" e))))

(test-case "a move to a side that the layout has not makes that side (#160)"
  (define made (dock-apply two (dock-move-tab-edit 'a '(end) 0)))
  (check-equal? (dock-node-at made '(end)) (dock-tabs '(a) 'a))
  (check-true (dock-side-open? (dock-side-of made 'end)))
  (check-equal? (center made) (dock-split 'horizontal (list (dock-tabs '(b) 'b) (dock-tabs '(c) 'c)) '(2 1)) "and leaves its old place")
  (check-equal? (sort (dock-panes made) symbol<?) (sort (dock-panes two) symbol<?)))

(test-case "insert and show: an application's own changes"
  (check-equal? (center (dock-insert (dock-layout (dock-tabs '())) 'a)) (dock-tabs '(a)))
  (check-equal? (dock-node-at (dock-insert two 'n '(center 1) #:index 0) '(center 1)) (dock-tabs '(n c) 'n))
  (check-equal? (dock-insert two 'b) (dock-apply two (dock-select-edit 'b)) "one that is there is selected")
  (check-exn #rx"no tab group" (lambda () (dock-insert two 'n '(center))))
  (check-false (dock-side-open? (dock-side-of (dock-set-side-open two 'start #f) 'start))))

;; ---- properties -------------------------------------------------------------------------------------

;; A layout from numbers: every generated case is a valid layout whose panes are 0 to n-1.
(define gen:shape      ; nested lists: a number is a group of that many tabs
  (let loop ([depth 3])
    (define group (gen:integer-in 1 3))
    (if (zero? depth)
        group
        (gen:choice group (gen:tuple (gen:one-of '(horizontal vertical)) (gen:list (loop (sub1 depth)) #:max-length 3)
                                     (gen:integer-in 1 9))))))
(define (build shape next)
  (match shape
    [(? number? n) (values (dock-tabs (range next (+ next n))) (+ next n))]
    [(list axis kids weight)
     (define-values (nodes after)
       (for/fold ([nodes '()] [at next] #:result (values (reverse nodes) at)) ([k (in-list (if (< (length kids) 2) (append kids '(1 1)) kids))])
         (define-values (n at*) (build k at))
         (values (cons n nodes) at*)))
     (values (dock-split axis nodes (cons weight (map (lambda (n) 2) (cdr nodes)))) after)]))
(define gen:layout
  (gen:map (gen:tuple gen:shape (gen:integer-in 0 2) (gen:integer-in 0 2) (gen:integer-in 0 2) gen:boolean)
           (lambda (v)
             (match-define (list shape s e b open?) v)
             (define-values (center after) (build shape 0))
             (define-values (sides _)
               (for/fold ([sides '()] [at after]) ([side '(start end bottom)] [n (list s e b)])
                 (values (cons (dock-side side (dock-tabs (range at (+ at n))) #:size (* 70 (add1 n)) #:open? open?) sides) (+ at n))))
             (apply dock-layout center (reverse sides)))))

;; Paths of every node, for edits that name one.
(define (paths l)
  (define (under n path)
    (cons path (if (dock-split? n)
                   (append* (for/list ([c (dock-split-children n)] [i (in-naturals)]) (under c (append path (list i)))))
                   '())))
  (append (under (dock-layout-center l) '(center))
          (append-map (lambda (s) (under (dock-side-content s) (list (dock-side-side s)))) (dock-layout-sides l))))
(define (pick xs n) (list-ref xs (modulo n (length xs))))
(define gen:pick (gen:integer-in 0 1000))
(define gen:edit-seed (gen:tuple (gen:integer-in 0 5) gen:pick gen:pick gen:pick))
(define (edit-for l seed)
  (match-define (list kind a b c) seed)
  (define panes (dock-panes l))
  (define pane (if (null? panes) 'none (pick panes a)))
  (define path (pick (paths l) b))
  (case kind
    [(0) (dock-move-tab-edit pane path (modulo c 4))]
    [(1) (dock-split-edit pane path (pick '(start end top bottom) c))]
    [(2) (define n (dock-node-at l path))
         (dock-resize-edit path (if (dock-split? n) (for/list ([w (dock-split-children n)] [i (in-naturals 1)]) (+ i c)) '(1 1)))]
    [(3) (dock-resize-side-edit (pick '(start end bottom) b) (add1 c))]
    [(4) (dock-close-edit pane)]
    [else (dock-select-edit pane)]))

;; No empty group but a part's only one, and no split directly inside a split of its axis.
(define (tidy? n [top? #t])
  (match n
    [(? dock-tabs?) (or top? (pair? (dock-tabs-panes n)))]
    [_ (for/and ([c (dock-split-children n)])
         (and (tidy? c #f) (not (and (dock-split? c) (eq? (dock-split-axis c) (dock-split-axis n))))))]))
(define (part-nodes l) (cons (dock-layout-center l) (map dock-side-content (dock-layout-sides l))))

(test-case "every edit keeps the panes, but a closed one, and says what it did"
  (check-property (make-config #:tests 500)
   (property ([l gen:layout] [seed gen:edit-seed])
     (define e (edit-for l seed))
     (define after (dock-apply l e))
     (define panes (sort (dock-panes l) <))
     (check-equal? (sort (dock-panes after) <) (if (dock-close-edit? e) (remove (dock-close-edit-pane e) panes) panes))
     (check-equal? (map dock-side-side (dock-layout-sides after)) (map dock-side-side (dock-layout-sides l)))
     (unless (equal? after l)
       (when (or (dock-move-tab-edit? e) (dock-split-edit? e) (dock-close-edit? e))
         (check-true (andmap tidy? (part-nodes after))))
       (match e
         [(dock-move-tab-edit p _ _) (check-true (dock-selected? after p))]
         [(dock-split-edit p _ _)
          (check-equal? (dock-node-at after (dock-find after p)) (dock-tabs (list p)) "alone in its new group")]
         [(dock-select-edit p) (check-true (dock-selected? after p))]
         [_ (void)])))))

(test-case "a run of edits: undoing by keeping the old layout works, as no edit changes a value in place"
  (check-property
   (property ([l gen:layout] [seeds (gen:list gen:edit-seed #:max-length 12)])
     (define (run) (for/fold ([l l]) ([s (in-list seeds)]) (dock-apply l (edit-for l s))))
     (define before (dock-panes l))
     (check-equal? (run) (run))
     (check-equal? (dock-panes l) before))))

(define (area r) (* (rect-w r) (rect-h r)))
(define gen:room (gen:tuple (gen:integer-in 0 1200) (gen:integer-in 0 900) (gen:one-of '(ltr rtl))))
(define (rects spots)
  (append* (for/list ([s spots]) (match s [(group-spot _ strip body) (list strip body)] [(? divider-spot?) (list (divider-spot-rect s))]))))

(test-case "strips, panes and dividers tile the dock, in either direction"
  (check-property (make-config #:tests 300)
   (property ([l gen:layout] [room gen:room])
     (match-define (list w h dir) room)
     (define rs (rects (dock-arrange l w h #:direction dir)))
     (check-equal? (apply + (map area rs)) (* w h) "no gap")
     (for ([r rs]) (check-true (and (>= (rect-x r) 0) (>= (rect-y r) 0) (<= (rect-right r) w) (<= (rect-bottom r) h)
                                    (>= (rect-w r) 0) (>= (rect-h r) 0))))
     (for ([pair (in-combinations rs 2)]) (check-true (rect-empty? (apply rect-intersect pair)) "no overlap")))))

(test-case "a divider's edit gives its part the size asked for, and moves no other divider of the split"
  (check-property (make-config #:tests 300)
   (property ([l gen:layout] [which gen:pick] [to (gen:integer-in 0 1000)] [dir (gen:one-of '(ltr rtl))])
     (define (dividers l) (filter divider-spot? (dock-arrange l 1000 800 #:direction dir)))
     (define all (dividers l))
     (unless (null? all)
       (define at (modulo which (length all)))
       (define d (list-ref all at))
       (match-define (divider-spot path index _ _ _ lo hi _) d)
       (define want (max lo (min hi to)))
       (define e (divider-edit l d want))
       (when e
         (define after (dividers (dock-apply l e)))
         (check-true (<= (abs (- (divider-spot-size (list-ref after at)) want)) 1) "within a pixel")
         (when index
           (for ([x all] [y after] #:when (and (equal? (divider-spot-path x) path) (divider-spot-index x)
                                               (not (= (divider-spot-index x) index))))
             (check-true (<= (abs (- (rect-x (divider-spot-rect x)) (rect-x (divider-spot-rect y)))) 1))
             (check-true (<= (abs (- (rect-y (divider-spot-rect x)) (rect-y (divider-spot-rect y)))) 1)))))))))

(test-case "a drop always marks a place in the dock and changes the layout"
  (check-property (make-config #:tests 500)
   (property ([l gen:layout] [which gen:pick] [x (gen:integer-in 0 999)] [y (gen:integer-in 0 799)] [dir (gen:one-of '(ltr rtl))])
     (define panes (dock-panes l))
     (define t (dock-drop l (dock-arrange l 1000 800 #:direction dir) 1000 800 x y (pick panes which)
                          (lambda (path x) (values 0 x)) #:direction dir))
     (when t
       (check-not-equal? (dock-apply l (drop-target-edit t)) l)
       (define r (drop-target-hint t))
       (check-true (and (>= (rect-x r) 0) (>= (rect-y r) 0) (<= (rect-right r) 1000) (<= (rect-bottom r) 800)))))))

(test-case "drops by place: middle, edges, a closed side panel, and right to left"
  (define l (dock-layout (dock-tabs '(a b)) (dock-side 'end (dock-tabs '()) #:size 200)))
  (define (at x y [dir 'ltr])
    (define t (dock-drop l (dock-arrange l 1000 800 #:direction dir) 1000 800 x y 'b (lambda (path x) (values 0 x)) #:direction dir))
    (and t (drop-target-edit t)))
  (check-false (at 500 400) "its own group's middle")
  (check-equal? (at 60 400) (dock-split-edit 'b '(center) 'start))
  (check-equal? (at 60 400 'rtl) (dock-split-edit 'b '(center) 'end))
  (check-equal? (at 500 770) (dock-split-edit 'b '(center) 'bottom))
  (check-equal? (at 500 780) (dock-move-tab-edit 'b '(bottom) 0) "nearer the dock's edge, a side the layout has not (#160)")
  (check-equal? (at 10 400) (dock-move-tab-edit 'b '(start) 0))
  (check-equal? (at 990 400) (dock-move-tab-edit 'b '(end) 0))
  (check-equal? (at 10 400 'rtl) (dock-move-tab-edit 'b '(end) 0))
  (check-equal? (at 10 10) (dock-move-tab-edit 'b '(center) 0) "a strip wins over the dock's edge"))
