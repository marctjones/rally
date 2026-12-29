#lang racket/base
;; Diagrams (rally #642): what a person and a program do with one. How places are found is tested beside the layout itself.
(require rackunit racket/list "../rally/main.rkt" "../rally/diagram.rkt" "../rally/element.rkt" "../rally/objects.rkt" "../rally/print.rkt" "../rally/draw.rkt" "../rally/test.rkt")

(define next (hash 'root '(a b) 'a '(c d) 'b (list (diagram-link 'd #:label "asks" #:dashed? #t)) 'c '() 'd '()))
(define (source [next next]) (diagram-source '(root) (lambda (t) (hash-ref next t '())) #:label symbol->string #:detail (lambda (t) (and (eq? t 'd) "the last"))))
(define (shown #:width [w 600] #:height [h 400] . options)
  (define d (keyword-apply diagram (map car (sort-options options)) (map cdr (sort-options options)) '()))
  (define hl (make-headless d #:width w #:height h)) (headless-frame! hl)
  (values d hl))
(define (sort-options options)
  (sort (let loop ([o options]) (if (null? o) '() (cons (cons (car o) (cadr o)) (loop (cddr o))))) keyword<? #:key car))
(define-syntax-rule (with-diagram (d hl option ...) body ...) (let-values ([(d hl) (shown option ...)]) body ...))
(define (at d key) (let ([r (diagram-part-rect d key)]) (values (+ (rect-x r) (/ (rect-w r) 2)) (+ (rect-y r) (/ (rect-h r) 2)))))
(define (drag! hl d key dx dy)
  (define-values (x y) (at d key))
  (headless-down! hl x y) (headless-move! hl (+ x (/ dx 2)) (+ y (/ dy 2))) (headless-move! hl (+ x dx) (+ y dy)) (headless-frame! hl))
(define (moved-by before after) (list (- (rect-x after) (rect-x before)) (- (rect-y after) (rect-y before))))

(test-case "what is reached is shown, each once, under what leads to it"
  (with-diagram (d hl '#:source (source))
    (define (y k) (rect-y (diagram-part-rect d k)))
    (check-true (< (y 'root) (y 'a) (y 'c)))
    (check-= (y 'a) (y 'b) 1)
    (check-false (diagram-part-rect d 'nobody))))

(test-case "a drag moves one part, and tells once, when it is let go"
  (define told '())
  (with-diagram (d hl '#:source (source) '#:on-move (lambda (p) (set! told (cons p told))))
    (define before (diagram-part-rect d 'a)) (define other (diagram-part-rect d 'b))
    (drag! hl d 'a 40 -10)
    (check-equal? (moved-by before (diagram-part-rect d 'a)) '(40.0 -10.0) "under the pointer")
    (check-equal? told '())
    (define-values (x y) (at d 'a)) (headless-up! hl x y) (headless-frame! hl)
    (check-equal? (map hash-keys told) '((a)))
    (check-equal? (moved-by before (diagram-part-rect d 'a)) '(40.0 -10.0))
    (check-equal? (diagram-part-rect d 'b) other)
    (check-equal? (property d 'selected) 'a)
    (check-equal? (read (open-input-string (format "~s" (car told)))) (car told) "the places are data")))

(test-case "places that a program gives are where the parts are; one that keeps its own puts the part back"
  (define places (signal (hash)))
  (with-diagram (d hl '#:source (source) '#:places places)
    (define before (diagram-part-rect d 'c))
    (drag! hl d 'c 30 30) (define-values (x y) (at d 'c)) (headless-up! hl x y) (headless-frame! hl)
    (check-equal? (diagram-part-rect d 'c) before "nothing stored it")
    (signal-set! places (hash 'c '(500 . 60))) (headless-frame! hl)
    (check-true (> (rect-x (diagram-part-rect d 'c)) (rect-x before)))))

(test-case "Escape puts a part back that is being dragged, and a part that may not move does not"
  (define told 0)
  (with-diagram (d hl '#:source (source) '#:on-move (lambda (_) (set! told (add1 told))))
    (define before (diagram-part-rect d 'a))
    (drag! hl d 'a 40 40) (headless-key! hl 'escape) (headless-frame! hl)
    (define-values (x y) (at d 'a)) (headless-up! hl x y) (headless-frame! hl)
    (check-equal? (diagram-part-rect d 'a) before)
    (check-equal? told 0))
  (with-diagram (d hl '#:source (source) '#:movable? #f)
    (define before (diagram-part-rect d 'a))
    (drag! hl d 'a 40 40)
    (check-equal? (diagram-part-rect d 'a) before)))

(test-case "arrows go to the nearest part that way, Shift moves the chosen one, Return activates it"
  (define heard '())
  ;; at places of its own: those found go by the width of the letters, which is another on other machines
  (define places (hash 'root '(200 . 30) 'a '(100 . 130) 'b '(260 . 130) 'c '(60 . 230) 'd '(330 . 230)))
  (with-diagram (d hl '#:source (source) '#:places places '#:on-select (lambda (t) (set! heard (cons t heard))) '#:on-activate (lambda (t) (set! heard (cons (list t) heard))))
    (root-focus! (headless-root hl) d)
    (for ([k '(down down left right down up)]) (headless-key! hl k) (headless-frame! hl))
    (check-equal? (reverse heard) '(root b a b d b))
    (headless-key! hl 'enter)
    (check-equal? (car heard) '(b))
    ;; the first puts its corner on whole units too, by up to a half, as the font has it
    (headless-key! hl 'right #:mods '(shift)) (headless-frame! hl)
    (define before (diagram-part-rect d 'b))
    (headless-key! hl 'right #:mods '(shift)) (headless-frame! hl)
    (check-equal? (moved-by before (diagram-part-rect d 'b)) '(10.0 0.0))
    (headless-key! hl 'end) (check-equal? (property d 'selected) 'd)
    (headless-key! hl #\r) (check-equal? (property d 'selected) 'root "a letter goes to the part with that name")))

(test-case "a screen reader hears a part's name, what it leads to and what leads to it"
  (with-diagram (d hl '#:source (source) '#:selected 'd '#:name "Plan")
    (define n (accessibility-root d))
    (define (of name) (findf (lambda (k) (equal? (accessibility-node-name k) name)) (accessibility-node-children n)))
    (define (said name) (cdr (assq 'description (accessibility-node-extras (of name)))))
    (check-equal? (accessibility-node-role n) 'list)
    (check-equal? (length (accessibility-node-children n)) 5)
    (check-equal? (said "a") "To c, d. From root")
    (check-equal? (said "b") "To d (asks). From root")
    (check-equal? (said "d") "the last. From a, b (asks)")
    (check-equal? (accessibility-node-presents (of "d")) 'd)
    (check-true (and (memq 'selected (accessibility-node-states (of "d"))) #t))
    ((hash-ref (accessibility-node-actions (of "a")) 'select) #f)
    (check-equal? (property d 'selected) 'a)))

(test-case "zooming keeps what is under the pointer, and 'fit shows all"
  (define chain (for/hash ([i 30]) (values i (list (add1 i)))))
  (define tall (diagram-source '(0) (lambda (i) (hash-ref chain i '()))))
  (with-diagram (d hl '#:source tall)
    (define-values (x y) (at d 2))
    (fire! d (make-wheel-event #:x x #:y y #:dy (- wheel-notch) #:mods (list (shortcut-mod)))) (headless-frame! hl)
    (check-true (> (property d 'zoom) 1))
    (define-values (x2 y2) (at d 2))
    (check-= x2 x 1) (check-= y2 y 1)
    (check-true (diagram-select! d 30)) (headless-frame! hl)
    (define r (diagram-part-rect d 30))
    (check-true (<= 0 (rect-y r) (rect-bottom r) 400) "one that is chosen comes into view"))
  (with-diagram (d hl '#:source tall '#:zoom 'fit)
    (check-true (<= 0 (rect-y (diagram-part-rect d 0)) (rect-bottom (diagram-part-rect d 30)) 400))))

(test-case "the wheel scrolls what is larger than the view, and is left to what is around a diagram that shows all of itself"
  (define (offset-after h)
    (define d (diagram #:source (source) #:height h))
    (define area (scroll-area (column d (column #:height 900))))
    (define hl (make-headless area #:width 600 #:height 400)) (headless-frame! hl)
    (define before (rect-y (diagram-part-rect d 'root)))
    (fire! d (make-wheel-event #:x 5 #:y 5 #:dy 1)) (headless-frame! hl)
    (list (positive? (scroll-area-offset area)) (< (rect-y (diagram-part-rect d 'root)) before)))
  (check-equal? (offset-after 390) '(#t #f))
  (check-equal? (offset-after 150) '(#f #t)))

(test-case "a source may change: the others keep their moved places, and what is gone is not chosen"
  (define now (signal (source)))
  (with-diagram (d hl '#:source now)
    (drag! hl d 'a 40 40) (define-values (x y) (at d 'a)) (headless-up! hl x y) (headless-frame! hl)
    (signal-set! now (source (hash 'root '(a)))) (headless-frame! hl)
    (check-false (diagram-part-rect d 'b))
    (check-equal? (hash-keys (property d 'places)) '(a))
    (signal-set! now (diagram-source '() (lambda (_) '()))) (headless-frame! hl)
    (check-false (diagram-part-rect d 'a))))

(test-case "a diagram may shrink or empty while a part of it is dragged"
  (define now (signal (source)))
  (with-diagram (d hl '#:source now)
    (drag! hl d 'd 40 40)
    (signal-set! now (diagram-source '(x) (lambda (_) '()))) (headless-frame! hl)
    (headless-move! hl 10 10) (headless-up! hl 10 10) (headless-frame! hl)
    (check-true (hash-empty? (property d 'places)))))

(test-case "lines of every kind are drawn: in a circle, to itself, twice between the same two, and each way it can flow"
  (define g (hash 1 (list 2 2 (diagram-link 1 #:label "again")) 2 (list 3 1) 3 (list 1 (diagram-link 4 #:arrow? #f)) 4 '()))
  (for* ([flow '(down right up left)] [lines '(curved square)])
    (with-diagram (d hl '#:source (diagram-source '(1) (lambda (i) (hash-ref g i)) #:shape (lambda (i) (list-ref '(box round ellipse diamond) (sub1 i)))
                                                  #:color (lambda (i) (and (= i 2) "#204080")) #:icon (lambda (i) (and (= i 3) 'link)))
                        '#:flow flow '#:lines lines)
      (drag! hl d 3 -200 15) (define-values (x y) (at d 3)) (headless-up! hl x y) (headless-frame! hl)
      (check-equal? (hash-count (property d 'places)) 1))))

(test-case "a wrong answer names what gave it"
  (check-exn #rx"#:label did not give a string" (lambda () (shown '#:source (diagram-source '(1) (lambda (_) '()) #:label (lambda (i) i))))))

(test-case "a command on a part, and one that asks for another part"
  (define done #f)
  (define join (command 'join "Join" #:takes (list (need symbol? "Which?") (need symbol? "To which?")) #:run (lambda (a b) (set! done (list a b)))))
  (define d (diagram #:source (source) #:selected 'a #:grow 1))
  (define c (column d #:commands (list join)))
  (define hl (make-headless c #:width 600 #:height 400)) (headless-frame! hl)
  (root-focus! (headless-root hl) d)
  (check-equal? (shown-object-value (focused-object c symbol?)) 'a)
  (check-equal? (length (shown-objects c symbol?)) 5)
  ((command-action join c)) (headless-frame! hl)
  ;; the chosen part is what it works on, and it asks for the other
  (define-values (x y) (at d 'd)) (headless-down! hl x y) (headless-up! hl x y) (headless-frame! hl)
  (check-equal? done '(a d)))

(test-case "it prints as wide as the page"
  (define wide (diagram-source '(0) (lambda (i) (if (eqv? i 0) (range 1 30) '()))))
  (define pages (paginate (diagram #:source wide #:zoom 'fit) #:paper 'a4))
  (check-equal? (length pages) 1)
  (check-true (> (bytes-length (pages->pdf pages)) 1000)))
