#lang racket/base
;; The gallery's page of diagrams (rally #642): one control for who reports to whom, for the parts of an agreement and for the steps of
;; some work. What they stand for is the page's; the diagram has things and what each leads to.
(require racket/contract/base racket/list
         "page.rkt" "../../rally/main.rkt" "../../rally/diagram.rkt" "../../rally/objects.rkt"
         (only-in "../../rally/element.rkt" element-absolute-bounds root-overlays)
         (only-in "../../rally/draw.rkt" rect-w rect-h rect-x rect-y)
         (only-in "../../rally/test.rkt" headless-down! headless-frame! headless-move! headless-right-click! headless-root headless-up!)
         (only-in "../../rally/private/controls/menu.rkt" menu-activate! menu-entries menu-item-label))
(provide (contract-out [diagram-pages (listof page?)]))

;; a thing of any of the three: next is a list of (id label-of-the-line dashed?)
(struct item (id name detail shape color next) #:transparent)
(define (it id name detail #:shape [shape 'box] #:color [color #f] . next)
  (item id name detail shape color (for/list ([n (in-list next)]) (if (pair? n) n (list n #f #f)))))
(define kinds
  (list
   (cons "Who reports to whom"
         (list (it 1 "Ada Birch" "Managing partner" 2 3 4 #:color "#2f6fd6")
               (it 2 "Ben Okafor" "Contracts" 5 6) (it 3 "Clara Voss" "Open source" 7 8 9) (it 4 "Dev Rao" "Privacy" 10)
               (it 5 "Eli Stone" "Associate") (it 6 "Fay Lund" "Associate") (it 7 "Gus Hall" "Associate") (it 8 "Hana Mori" "Associate")
               (it 9 "Ivo Kern" "Engineer") (it 10 "Jo Park" "Associate" '(9 "asks" #t))))
   (cons "Parts of an agreement"
         (list (it 1 "Master agreement" "12 March" 2 3 4) (it 2 "License terms" #f '(5 "defines" #f) 6) (it 3 "Data processing addendum" "v2" 7)
               (it 4 "Order form" "No. 3" '(2 "refers to" #t) 8) (it 5 "Open source notices" #f) (it 6 "Definitions" #f)
               (it 7 "Security measures" "Annex II" '(6 "refers to" #t)) (it 8 "Price list" #f)))
   (cons "Steps of a review"
         (list (it 1 "Request comes in" #f 2 #:shape 'round) (it 2 "Copyleft license?" #f '(3 "yes" #f) '(4 "no" #f) #:shape 'diamond)
               (it 3 "Lawyer reviews" "3 days" 5) (it 4 "Approve" #f 6 #:color "#23804f")
               (it 5 "Changes needed?" #f '(1 "yes" #f) '(4 "no" #f) #:shape 'diamond) (it 6 "Done" #f #:shape 'round)))))

(define (view)
  (define kind (signal (car kinds)))
  (define flow (signal 'down))
  (define square? (signal #f))
  (define fit? (signal #f))
  (define things (signal (cdar kinds)))
  (define places (signal (hash)))
  (define heard (signal "Drag a part, or right-click one."))
  (define (say! f . args) (signal-set! heard (apply format f args)))
  (define (show! k) (signal-set! kind k) (signal-set! places (hash)) (signal-set! things (cdr k)))
  (define (source now)
    (define (by-id id) (findf (lambda (t) (equal? (item-id t) id)) now))
    (diagram-source now (lambda (t) (for*/list ([n (in-list (item-next t))] [to (in-value (by-id (first n)))] #:when to)
                                      (diagram-link to #:label (second n) #:dashed? (third n))))
                    #:key item-id #:label item-name #:detail item-detail #:shape item-shape #:color item-color))
  (define (change! t f) (signal-update! things (lambda (now) (for/list ([x (in-list now)]) (if (equal? (item-id x) (item-id t)) (f x) x)))))
  (define commands
    (list (command 'join "Join to…"
                   #:takes (list (need item? "Join which part?") (need item? (lambda (t) (format "Join ~a to" (item-name t)))))
                   #:run (lambda (a b)
                           (change! a (lambda (x) (struct-copy item x [next (append (item-next x) (list (list (item-id b) #f #f)))])))
                           (say! "~a leads to ~a." (item-name a) (item-name b))))
          (command 'take-out "Take out" #:takes (list (need item? "Take out which part?"))
                   #:run (lambda (t)
                           (signal-update! things (lambda (now) (filter (lambda (x) (not (equal? (item-id x) (item-id t)))) now)))
                           (say! "~a is gone." (item-name t))))))
  (column #:gap 10 #:padding 4 #:grow 1 #:commands commands
          (row #:gap 10 #:align 'center
               (choice kinds #:label car #:key 'kind #:name "What it shows" #:selected kind #:on-change show!)
               (choice '(down right up left) #:label (lambda (way) (string-titlecase (symbol->string way))) #:key 'flow #:name "Flows" #:selected flow
                       #:on-change (lambda (way) (signal-set! places (hash)) (signal-set! flow way)))
               (checkbox "Square lines" #:key 'square #:checked? square? #:on-change (lambda (v) (signal-set! square? v)))
               (checkbox "Fit" #:key 'fit #:checked? fit? #:on-change (lambda (v) (signal-set! fit? v)))
               (button "Lay out again" #:key 'again #:enabled? (signal-map (lambda (p) (positive? (hash-count p))) places)
                       #:action (lambda () (signal-set! places (hash)) (say! "All are back where they were found."))))
          (text heard #:key 'heard #:live 'polite)
          (diagram #:key 'diagram #:name "Diagram" #:grow 1 #:min-height 260 #:source (signal-map source things)
                   #:flow flow #:lines (signal-map (lambda (s) (if s 'square 'curved)) square?) #:zoom (signal-map (lambda (fit) (if fit 'fit 1)) fit?)
                   #:places places #:on-move (lambda (now) (signal-set! places now) (say! "~a moved by hand." (hash-count now)))
                   #:on-activate (lambda (t) (say! "Opened ~a." (item-name t))))))

(define (middle-of el key)
  (define d (part el 'diagram))
  (define b (element-absolute-bounds d))
  (define r (diagram-part-rect d key))
  (values (+ (rect-x b) (rect-x r) (/ (rect-w r) 2)) (+ (rect-y b) (rect-y r) (/ (rect-h r) 2))))

(define diagram-page
  (page 'diagram "Diagrams" #:icon 'share
        #:about "Parts laid out by what each leads to. Drag one, or press Shift and an arrow key, and it stays where you put it. Right-click one to join it to another."
        #:view view
        #:exercise (exercise "Drag a part about"
                             (lambda (el r) (lambda (i) (press! r (if (even? i) 'down 'up)))))
        #:checks
        (list
         (check "a part that is dragged stays there, and the others where they were"
                (lambda (hl el)
                  (define d (part el 'diagram))
                  (define other (diagram-part-rect d 3))
                  (define-values (x y) (middle-of el 2))
                  (headless-down! hl x y) (headless-move! hl (+ x 20) (+ y 6)) (headless-frame! hl) (headless-up! hl (+ x 20) (+ y 6)) (headless-frame! hl)
                  (define-values (x* y*) (middle-of el 2))
                  (expect "moved" (list (- x* x) (- y* y)) '(20.0 6.0))
                  (expect "the other" (diagram-part-rect d 3) other)
                  (click! hl (part el 'again))
                  (define-values (x2 y2) (middle-of el 2))
                  (expect "back" (list x2 y2) (list x y))))
         (check "a part is joined to another by pointing at it"
                (lambda (hl el)
                  (define-values (x y) (middle-of el 5))
                  (headless-right-click! hl x y) (headless-frame! hl)
                  (define m (findf menu? (root-overlays (headless-root hl))))
                  (expect "the menu" (menu-item-label (car (menu-entries m))) "Join to…")
                  (menu-activate! m 0) (headless-frame! hl)
                  (define-values (x2 y2) (middle-of el 10))
                  (headless-down! hl x2 y2) (headless-up! hl x2 y2) (headless-frame! hl)
                  (expect "said" (said el 'heard) "Eli Stone leads to Jo Park."))))))
(define diagram-pages (list diagram-page))
