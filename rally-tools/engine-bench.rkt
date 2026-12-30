#lang racket/base
;; The engine's costs (rally #131, #132, #133, #134, #147; docs/DESIGN.md §10): counts of work done and
;; times, headless, for the tree, the frame and the paint. Run it before and after an engine change:
;;
;;   racket rally-tools/engine-bench.rkt [--sizes 1000,10000] [--only NAME,...] [--runs 5]
;;
;; Counts are exact and are what to compare; times are the median of --runs and are noisy on a shared
;; machine. A scenario prints one line: its name, its size, the time, then its counts.
;;
;;   build       (apply column children): the constructor
;;   append      append-child! one at a time, to a parent in a root
;;   reverse     set-children! with the children reversed
;;   keyed       a keyed list (view.rkt's keyed-children!): one item removed, one put first, all reversed
;;   scrolled-*  a keyed list of texts in a scroll area, and the same as the language's `each` makes it: another text for
;;               one item, and for all of them (#686); and a table of n cells with gaps, all changed (#704)
;;   detach      n elements bound to one signal leave a root (#31)
;;   deep-*      a tree of rows and columns ten wide, about `size` leaves: its first frame, a full
;;               paint, a property read by every element, Tab's focus order, a pointer move, and
;;               one leaf's size changed (how many layout hooks run, how many elements paint)
;;   pane        a keystroke's worth: a leaf grows inside a fixed-size clipped pane beside other
;;               panes; the layouts and paints outside the pane are the count (#133, #147)
;;   memory      bytes an element takes, in trees of about 100,000: new, and after a first frame
;;   window      a window of real controls, painted whole (the frame C1 made 6% slower)
(require racket/list racket/math racket/format racket/string racket/cmdline
         "../rally/private/tree/element.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/runtime/root.rkt" "../rally/private/runtime/view.rkt" "../rally/private/tree/signal.rkt" "../rally/private/base/geom.rkt"
         "../rally/private/host/headless.rkt" "../rally/private/controls/simple.rkt" "../rally/private/elements/text-field.rkt" "../rally/private/elements/text.rkt" "../rally/private/elements/scroll-area.rkt" "../rally/private/language/live.rkt" "../rally/private/theme/default.rkt"
         "../rally/private/elements/list-view.rkt" "../rally/private/elements/signal-view.rkt" "../rally/private/mechanisms/item-source.rkt" (only-in "../rally/private/drawing/look.rkt" label-layouts-made))

(define sizes '(1000 10000))
(define only #f)
(define runs 5)
(command-line
 #:once-each
 ["--sizes" s "comma-separated sizes (default 1000,10000)" (set! sizes (map string->number (string-split s ",")))]
 ["--only" s "comma-separated scenario names" (set! only (string-split s ","))]
 ["--runs" s "timed runs per scenario (default 5)" (set! runs (string->number s))])

;; ---- counted elements -----------------------------------------------------------------------------

(define layouts 0)   ; layout hooks run (leaves and panels)
(define paints 0)    ; paint hooks run
(define outside-layouts 0)   ; of those, on elements marked 'outside
(define outside-paints 0)
(define (count! el what)
  (define out? (element-datum el 'outside #f))
  (cond [(eq? what 'layout) (set! layouts (add1 layouts)) (when out? (set! outside-layouts (add1 outside-layouts)))]
        [else (set! paints (add1 paints)) (when out? (set! outside-paints (add1 outside-paints)))]))
(define (reset-counts!) (set! layouts 0) (set! paints 0) (set! outside-layouts 0) (set! outside-paints 0))

;; A leaf of a set size.
(define-element leaf
  #:properties (properties [w 2 measure] [h 2 measure] [tint 0 paint])
  #:intrinsic (lambda (el) (size (property el 'w) (property el 'h)))
  #:layout (lambda (el c) (count! el 'layout) (constraints-clamp c (size (property el 'w) (property el 'h))))
  #:paint (lambda (el g w h) (count! el 'paint))
  #:focusable? #t)
;; A stack that counts: the stack type's own layout under a counter.
(define-element cstack
  #:properties (properties [orientation 'vertical measure] [gap 0 measure] [padding 0 measure] [align 'start measure])
  #:intrinsic (element-type-intrinsic stack-type)
  #:layout (lambda (el c) (count! el 'layout) ((element-type-layout stack-type) el c))
  #:paint (lambda (el g w h) (count! el 'paint)))

(define (mark-outside! el)
  (hash-set! (element-data el) 'outside #t)
  (for ([k (in-list (element-children el))]) (mark-outside! k)))

;; ---- measuring ------------------------------------------------------------------------------------

(define (median xs) (list-ref (sort xs <) (quotient (length xs) 2)))
;; (setup) makes a fresh subject; (run subject) is timed. The counts are the last run's.
(define (measure name n setup run)
  (when (or (not only) (member name only))
    (define times
      (for/list ([i (in-range runs)])
        (define subject (setup))
        (collect-garbage)
        (reset-counts!)
        (define t0 (current-inexact-milliseconds))
        (run subject)
        (- (current-inexact-milliseconds) t0)))
    (printf "~a ~a: ~a ms  layouts ~a paints ~a  outside: layouts ~a paints ~a\n"
            (~a name #:min-width 14) (~a n #:min-width 7 #:align 'right)
            (~r (median times) #:precision 2 #:min-width 9) layouts paints outside-layouts outside-paints)
    (flush-output)))

;; The bytes each element of a tree takes: (make) builds the tree, and what it returns is all that is kept.
(define (measure-memory name make)
  (when (or (not only) (member "memory" only))
    (define (used) (for ([_ (in-range 3)]) (collect-garbage)) (current-memory-use))
    (make)   ; what a first one leaves behind, a type's caches and a font, is not the elements'
    (define before (used))
    (define kept (make))
    (define after (used))
    (define n (count-elements (if (pair? kept) (car kept) kept)))
    (printf "~a ~a: ~a bytes an element\n" (~a "memory " name #:min-width 28) (~a n #:min-width 7 #:align 'right)
            (exact-round (/ (- after before) n)))
    (flush-output)))

(define (leaves n) (for/list ([i (in-range n)]) (leaf)))

;; A tree ten wide of rows and columns in turn with about n leaves, and its leaves.
(define (deep-tree n)
  (define depth (max 1 (inexact->exact (round (/ (log n) (log 10))))))
  (let build ([d depth] [o 'vertical])
    (if (zero? d)
        (leaf)
        (apply cstack #:orientation o
               (for/list ([i (in-range 10)]) (build (sub1 d) (if (eq? o 'vertical) 'horizontal 'vertical)))))))
(define (first-leaf el) (if (leaf? el) el (first-leaf (car (element-children el)))))
(define (last-leaf el) (if (leaf? el) el (last-leaf (last (element-children el)))))
(define (count-elements el) (add1 (for/sum ([k (in-list (element-children el))]) (count-elements k))))

(define (rooted el [w 1200] [h 1200])
  (make-headless el #:width w #:height h #:theme light-theme))

;; ---- the scenarios --------------------------------------------------------------------------------

(for ([n (in-list sizes)])
  (measure "build" n (lambda () (leaves n)) (lambda (kids) (apply cstack kids)))

  (measure "append" n
           (lambda () (define p (cstack)) (rooted p) (cons p (leaves n)))
           (lambda (s) (for ([k (in-list (cdr s))]) (append-child! (car s) k))))

  (measure "reverse" n
           (lambda () (define p (apply cstack (leaves n))) (rooted p) p)
           (lambda (p) (set-children! p (reverse (element-children p)))))

  (let ()
    (define (keyed-setup)
      (define items (signal (for/list ([i (in-range n)]) i)))
      (define p (cstack))
      (keyed-children! p items #:key values #:make (lambda (i) (leaf)))
      (define hl (rooted p))
      (list items hl))
    (define ((keyed-run change) s)
      (signal-update! (car s) change)
      (headless-frame! (cadr s)))
    (measure "keyed-remove" n keyed-setup (keyed-run (lambda (l) (remove (quotient n 2) l))))
    (measure "keyed-first" n keyed-setup (keyed-run (lambda (l) (cons -1 l))))
    (measure "keyed-reverse" n keyed-setup (keyed-run reverse)))

  (let ()
    (define count 0)
    (define ((setup view))
      (define items (signal (for/list ([i (in-range n)]) (cons i "0"))))
      (define hl (make-headless (scroll-area (view items)) #:width 400 #:height 600 #:theme light-theme))
      (headless-frame! hl)
      (define s (list items hl))
      (one s) (one s)
      s)
    (define (one s) (run s (lambda (x) (= (car x) (modulo (* 7 count) n)))))
    (define (all s) (run s (lambda (x) #t)))
    (define (run s which?)
      (set! count (add1 count))
      (signal-update! (car s) (lambda (l) (for/list ([x (in-list l)]) (if (which? x) (cons (car x) (number->string count)) x))))
      (headless-frame! (cadr s)))
    (define (plain items) (keyed-view items #:key car (lambda (x) (inputs text-type (cdr x)))))
    (define (each items) (each-child items car (lambda (x) (text (signal-map cdr x))) '() '()))
    (measure "scrolled-one" n (setup plain) one)
    (measure "scrolled-all" n (setup plain) all)
    (measure "scrolled-each-one" n (setup each) one)
    (measure "scrolled-each-all" n (setup each) all)
    ;; cells that do not touch, so that each is damage of its own
    (define (cells items)
      (apply column #:gap 2 (for/list ([_ (in-range (quotient n 12))])
                              (apply row #:gap 6 (for/list ([_ 12]) (text (signal-map (lambda (l) (cdar l)) items) #:width 24))))))
    (measure "scrolled-cells" n (setup cells) all))

  (measure "detach" n
           (lambda ()
             (define s (signal 0))
             (define top (apply column (for/list ([i (in-range n)]) (leaf #:tint s))))
             (void (make-root top))
             top)
           (lambda (top) (set-children! top '())))

  (measure "deep-build" n (lambda () #f) (lambda (_) (deep-tree n)))
  (measure "deep-frame1" n (lambda () (deep-tree n)) (lambda (t) (rooted t)))
  (let ()
    (define (setup) (define t (deep-tree n)) (list t (rooted t)))
    (measure "deep-paint" n setup (lambda (s) (headless-paint-all! (cadr s))))
    (measure "deep-context" n setup
             (lambda (s) (let loop ([el (car s)])
                           (property el 'direction) (element-enabled? el)
                           (for ([k (in-list (element-children el))]) (loop k)))))
    (measure "deep-tab" n setup (lambda (s) (focus-order (headless-root (cadr s)))))
    (measure "deep-move" n setup
             (lambda (s) (for ([i (in-range 100)]) (headless-move! (cadr s) (+ 1 (modulo i 50)) 1))))
    (measure "deep-grow" n setup
             (lambda (s) (set-property! (last-leaf (car s)) 'w 3) (headless-frame! (cadr s))))
    (measure "deep-tint" n setup
             (lambda (s) (set-property! (first-leaf (car s)) 'tint 1) (headless-frame! (cadr s))))
    (measure "deep-theme" n setup
             (lambda (s) (root-set-theme! (headless-root (cadr s)) dark-theme) (headless-frame! (cadr s))))))

(let ()
  (define n 100000)
  (define (shown t) (list t (rooted t)))
  (define (labelled) (apply column (for/list ([_ (in-range (quotient n 10))]) (apply row (for/list ([i (in-range 9)]) (text "Label"))))))
  (define (buttons) (apply column (for/list ([_ (in-range (quotient n 100))]) (apply row (for/list ([i (in-range 9)]) (button "Button"))))))
  (measure-memory "leaves" (lambda () (apply cstack (leaves n))))
  (measure-memory "leaves, 3 properties" (lambda () (apply cstack (for/list ([i (in-range n)]) (leaf #:w 3 #:h 3 #:tint 1)))))
  (measure-memory "tree" (lambda () (deep-tree n)))
  (measure-memory "tree, shown" (lambda () (shown (deep-tree n))))
  (measure-memory "labels" labelled)
  (measure-memory "labels, shown" (lambda () (shown (labelled))))
  (measure-memory "buttons, shown" (lambda () (shown (buttons)))))

;; A leaf grows inside a fixed-size, clipped pane; four other panes of 200 leaves sit beside it,
;; under three levels of panels.
(let ()
  (define (setup)
    (define field (leaf #:w 10 #:h 10))
    (define pane (cstack #:width 200 #:height 200 #:clip-children? #t (cstack (cstack field (leaf)) (leaf))))
    (define others (for/list ([i (in-range 4)]) (apply cstack #:width 200 #:height 200 (leaves 200))))
    (for-each mark-outside! others)
    (define top (cstack #:padding 4 (cstack #:orientation 'horizontal (apply cstack #:orientation 'horizontal pane others))))
    (hash-set! (element-data top) 'outside #t)
    (for ([k (in-list (element-children top))])
      (hash-set! (element-data k) 'outside #t)
      (for ([k2 (in-list (element-children k))]) (hash-set! (element-data k2) 'outside #t)))
    (list field (rooted top 1100 300)))
  (measure "pane-grow" 800 setup
           (lambda (s) (set-property! (car s) 'w 20) (headless-frame! (cadr s))))
  (measure "pane-tint" 800 setup
           (lambda (s) (set-property! (car s) 'tint 1) (headless-frame! (cadr s)))))

;; A window of real controls, painted whole.
(let ()
  (define (setup)
    (rooted
     (column #:padding 12 #:gap 8
             (apply row #:gap 6 (for/list ([i 8]) (button (format "Action ~a" i))))
             (apply column #:gap 4
                    (for/list ([r (in-range 14)])
                      (row #:gap 12 (checkbox (format "Option ~a" r)) (text-field (format "Value ~a" r))
                           (text (format "Row ~a: the quick brown fox jumps over the lazy dog" r))
                           (button "Edit") (button "Remove")))))
     900 640))
  (measure "window-paint" 100 setup (lambda (hl) (for ([i (in-range 100)]) (headless-paint-all! hl)))))

;; Text (rally #164): what labels and list rows cost to measure and draw. Every run has strings of its own,
;; so no layout is kept from one run to the next; `again` scenarios draw strings that were drawn before.
;; The counts are of this file's own elements, so they are 0 here; the text layouts made are printed last.
(let ()
  (define n 2000)
  (define turn 0)
  (define (labels)
    (set! turn (add1 turn))
    (apply column #:gap 2 (for/list ([i (in-range n)]) (text (format "Label ~a.~a: the quick brown fox" turn i)))))
  (define made-before (label-layouts-made))
  (measure "labels-frame1" n labels (lambda (t) (rooted t 600 1200)))
  (measure "labels-theme" n (lambda () (rooted (labels) 600 1200))
           (lambda (hl) (root-set-theme! (headless-root hl) dark-theme) (headless-frame! hl)))
  (define rows 100000)
  (define (a-list)
    (set! turn (add1 turn))
    (list-view #:source (list-source (build-vector rows values) #:label (lambda (i) (format "Row ~a.~a of the list" turn i)))))
  (define (shown) (define el (a-list)) (cons el (rooted el 600 1200)))
  (measure "list-frame1" rows a-list (lambda (el) (rooted el 600 1200)))
  (measure "list-page" rows shown
           (lambda (s) (for ([i (in-range 1 11)]) (list-view-scroll-to! (car s) (* i 100)) (headless-frame! (cdr s)))))
  (measure "list-hover" rows shown
           (lambda (s) (for ([i (in-range 20)]) (headless-move! (cdr s) 50 (+ 10 (* i 24))))))
  ;; rows of different heights (rally #138): told by a function, and as high as their elements, with text that wraps
  (define (told-list)
    (list-view #:source (list-source (build-vector rows values) #:label number->string) #:row-height (lambda (i) (+ 20 (modulo (* i 7) 30)))))
  (define (content-list)
    (set! turn (add1 turn)) (define t turn)
    (list-view #:source (list-source (build-vector rows values) #:label number->string) #:row-height 'content
               #:row (lambda (i selected?)
                       (text (apply string-append (format "Row ~a.~a" t i) (for/list ([_ (modulo (* i 7) 30)]) " and some more")) #:wrap? #t))))
  (define (in-window make) (lambda () (define el (make)) (cons el (rooted el 600 1200))))
  (for ([(name make) (in-parallel '("told" "content") (list told-list content-list))])
    (measure (string-append name "-page") rows (in-window make)
             (lambda (s) (for ([i (in-range 1 11)]) (list-view-scroll-to! (car s) (* i 100)) (headless-frame! (cdr s)))))
    (measure (string-append name "-wheel") rows (in-window make)
             (lambda (s) (for ([i (in-range 10)]) (root-pointer! (headless-root (cdr s)) 'wheel 50 50 #:dy 1) (headless-frame! (cdr s))))))
  ;; rows too wide for the list: each is shortened with "…"; then the window grows 4 px at a time
  (define (wide-list)
    (set! turn (add1 turn))
    (list-view #:source (list-source (build-vector rows values)
                                     #:label (lambda (i) (format "Row ~a.~a: the quick brown fox jumps over the lazy dog" turn i)))))
  (measure "wide-frame1" rows wide-list (lambda (el) (rooted el 220 1200)))
  (measure "wide-resize" rows (lambda () (rooted (wide-list) 220 1200))
           (lambda (hl) (for ([w (in-range 224 324 4)]) (headless-resize! hl w 1200) (headless-frame! hl))))
  (printf "text layouts made in the text scenarios: ~a\n" (- (label-layouts-made) made-before)))
