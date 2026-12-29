#lang racket/base
;; What stands beside, over or under the text in a text view (rally #537): drawn where it says, on paper and without, pressed on, told of, edited with the text, printed, and in headers.
;; How the rows go round it is rally-beside-text-test.rkt's.
(require rackunit racket/list racket/string "../rally/main.rkt" "../rally/editor.rkt" "../rally/print.rkt" "../rally/test.rkt" "../rally/element.rkt" "../rally/draw.rkt"
         (only-in "pixels.rkt" get-argb-pixels))

(define gap 16)
(define (dot color) (render-picture 10 10 (lambda (g) (fill-rect! g color 0 0 10 10))))
(define (picture color w h [name ""]) (inline-image (dot color) #:width w #:height h #:description name))
(define anchor "\uFFFC")
;; a text with a name at each of its anchors, from 0 on
(define (anchored s [more empty-property-set])
  (make-editor-state s #:extensions (list (history-extension) (rich-text-extension))
                     #:properties (for/fold ([p more]) ([m (regexp-match-positions* (regexp anchor) s)] [i (in-naturals)]) (property-set-put p (car m) (cdr m) 'floating i))))
(define words (string-join (for/list ([i 200]) (list-ref '("some" "words" "to" "fill" "a" "row") (modulo (* i i) 6))) " "))

(struct shown (view window document said))
(define (show d says #:width [width 360] #:height [height 460] #:more [more values])
  (define document (signal d #:equal? eq?))
  (define said (signal (lambda (name) (hash-ref says name #f)) #:equal? eq?))
  (define view (more (text-view document #:on-change (lambda (d _tr) (signal-set! document d)) #:floating said #:styled? #t)))
  (define hl (make-headless view #:width width #:height height #:theme light-theme))
  (root-focus! (headless-root hl) view) (headless-frame! hl)
  (shown view hl document said))
(define (paged setup) (lambda (v) (set-property! v 'pages setup) v))
(define (frame! p) (headless-frame! (shown-window p)))
(define (pixel p x y)
  (define bs (make-bytes 4))
  (get-argb-pixels (headless-picture (shown-window p)) (inexact->exact (floor x)) (inexact->exact (floor y)) 1 1 bs)
  (bytes->list (subbytes bs 1)))
(define (press! p x y #:button [button 'left]) (for ([type '(pointer-down pointer-up)]) (root-pointer! (headless-root (shown-window p)) type x y #:button button #:clicks 1)) (frame! p))
(define (key! p key . mods) (root-key! (headless-root (shown-window p)) 'key-down key #:mods mods) (frame! p))
(define (selected p) (call-with-values (lambda () (text-view-selection (shown-view p))) list))
(define (text p) (editor-state-string (signal-peek (shown-document p))))
(define (nodes p) (let flat ([l (accessibility-nodes (shown-view p))]) (append-map (lambda (n) (cons n (flat (filter accessibility-node? (accessibility-node-children n))))) l)))
(define (box-of p name) (for/first ([n (nodes p)] #:when (equal? (accessibility-node-name n) name)) (accessibility-node-bounds n)))
(define (at v pos) (text-view-position-rect v pos))
(define red '(255 0 0))
(define blue '(0 0 255))

(define (paper #:header [header #f]) (page-setup #:paper '(300 . 400) #:margins 50 #:header header))
(define left (/ (- 360 8 300) 2))      ; of the sheet, in the window

(test-case "a picture stands beside the text without pages, and the rows next to it are shorter"
  (define p (show (anchored (string-append anchor words)) (hash 0 (floating (picture "red" 100 80 "Red") #:x 'left #:y 0))))
  (define b (box-of p "Red"))
  (check-equal? (list (rect-w b) (rect-h b)) '(100 80))
  (check-equal? (pixel p (+ (rect-x b) 5) (+ (rect-y b) 5)) red) (check-equal? (pixel p (+ (rect-x b) 95) (+ (rect-y b) 75)) red)
  (define v (shown-view p))
  (check-= (rect-x (at v 1)) (+ (rect-right b) 8) 1)
  (define below (for/first ([i (in-range 1 900)] #:when (let ([r (at v i)]) (and r (> (rect-y r) (+ (rect-bottom b) 8))))) (at v i)))
  (check-true (< (rect-x below) (+ (rect-x b) 3)) (format "~a beside ~a: ~a" below b (for/fold ([l '()] #:result (reverse l)) ([i 200]) (define r (at v i)) (if (or (not r) (and (pair? l) (= (cadr (car l)) (rect-y r)))) l (cons (list i (rect-y r) (rect-x r)) l)))))
  ;; the answer is another: the text goes back
  (signal-set! (shown-said p) (lambda (name) #f)) (frame! p)
  (check-false (box-of p "Red")) (check-true (< (rect-x (at v 1)) (+ (rect-x b) 3))))

(test-case "a press on a picture selects its character, Delete takes it away and Undo brings it back"
  (define p (show (anchored (string-append "one\n" anchor words)) (hash 0 (floating (picture "red" 100 80 "Red")))))
  (define b (box-of p "Red"))
  (press! p (+ (rect-x b) 50) (+ (rect-y b) 40))
  (check-equal? (selected p) '(4 5))
  (check-not-equal? (pixel p (+ (rect-x b) 50) (+ (rect-y b) 40)) red "it is tinted")
  (key! p 'backspace)
  (check-false (box-of p "Red")) (check-equal? (string-length (text p)) (+ 4 (string-length words)))
  (key! p #\z 'meta)
  (check-= (rect-x (box-of p "Red")) (rect-x b) 0.01)
  (press! p 20 (+ (rect-y b) 40)) (check-equal? (apply - (selected p)) 0 "beside it the press is for the text")
  (press! p (+ (rect-x b) 50) (+ (rect-y b) 40) #:button 'right) (check-equal? (selected p) '(4 5)))

(test-case "over the text and under it, from its own line"
  (define s (string-append "MMMMMMMM" anchor "MMMM\nnext"))
  (define (shown-as stands) (show (anchored s) (hash 0 (floating (picture "red" 100 60 "Red") #:stands stands #:x 0 #:y 0 #:y-from 'line))))
  (define (reds p) (define b (box-of p "Red")) (for*/sum ([x (in-range 1 60)] [y (in-range 1 20)]) (if (equal? red (pixel p (+ (rect-x b) x) (+ (rect-y b) y))) 1 0)))
  (check-equal? (reds (shown-as 'over)) (* 59 19))
  (define p (shown-as 'under))
  (check-true (< 200 (reds p) (* 59 19)) "the letters are over it")
  (press! p (+ (rect-x (box-of p "Red")) 30) (+ (rect-y (box-of p "Red")) 5))
  (check-equal? (apply - (selected p)) 0 "one under the text is not pressed on"))

(test-case "on paper it stands by the page's corner or its text, is cut at the paper, and goes along with its page"
  (define s (string-append anchor anchor anchor words "\n" words))
  (define p (show (anchored s) (hash 0 (floating (picture "red" 40 30 "Red") #:stands 'over #:x 'right #:x-from 'page #:y 'bottom #:y-from 'page)
                                     1 (floating (picture "blue" 40 30 "Blue") #:stands 'over #:x 'center #:y 'top #:y-from 'text)
                                     2 (floating (picture "red" 60 20 "Out") #:stands 'over #:x -30 #:x-from 'page #:y 100 #:y-from 'page)) #:more (paged (paper))))
  (check-equal? (box-of p "Red") (rect (+ left 260) (+ gap 370) 40 30))
  (check-equal? (box-of p "Blue") (rect (+ left 130) (+ gap 50) 40 30))
  (check-equal? (pixel p (+ left 299) (+ gap 399)) red) (check-equal? (pixel p (+ left 140) (+ gap 55)) blue)
  (check-equal? (pixel p (+ left 10) (+ gap 110)) red) (check-not-equal? (pixel p (- left 5) (+ gap 110)) red)
  (text-view-scroll-to-page! (shown-view p) 2) (frame! p)
  (check-false (box-of p "Red")) (check-true (> (text-view-page-at (shown-view p) 900) 1)))

(test-case "a picture that takes room goes to the next page with its paragraph when it has no room there"
  (define s (string-append (string-append* (for/list ([_ 10]) "line\n")) anchor "with it\nafter"))
  (define p (show (anchored s) (hash 0 (floating (picture "red" 80 150 "Red"))) #:more (paged (paper)) #:height 900))
  (check-equal? (text-view-page-at (shown-view p) 50) 2)
  (check-= (rect-y (box-of p "Red")) (+ gap 400 gap 50) 0.01))

(test-case "an element stands there, is a child of the view and has its presses; the text goes round its size"
  (define pressed 0)
  (define p (show (anchored (string-append anchor words)) (hash 0 (floating (inline-view (inputs button-type #:key 'go (inputs text-type "Go") #:action (lambda () (set! pressed (add1 pressed))))) #:x 'left))))
  (define b (box-of p "Go"))
  (check-true (rect? b))
  (check-= (rect-x (at (shown-view p) 1)) (+ (rect-right b) 8) 1.01)
  (press! p (+ (rect-x b) 10) (+ (rect-y b) 8))
  (check-equal? pressed 1) (check-equal? (selected p) '(0 0)))

(test-case "the pages a printer gets have the pictures too"
  (define d (anchored (string-append anchor words)))
  (define says (lambda (name) (floating (picture "red" 40 30) #:stands 'over #:x 0 #:x-from 'page #:y 0 #:y-from 'page)))
  (define pages (paginate-text d (paper) #:floating says))
  (define bs (make-bytes 4))
  (define drawn (render-picture 300 400 (lambda (g) ((print-page-draw (car pages)) g))))
  (get-argb-pixels drawn 20 15 1 1 bs)
  (check-equal? (bytes->list (subbytes bs 1)) red))

(test-case "in a header a picture stands on the paper, whether the header is edited or not"
  (define header (anchored (string-append anchor "Letterhead\n")))
  (define p (show (anchored "body") (hash 0 (floating (picture "red" 40 30) #:stands 'beside #:x 0 #:x-from 'page #:y 0))
                  #:more (paged (paper #:header (lambda (_n _count) (margin-text header #:on-change void))))))
  (define (reds) (for/list ([y (in-range gap (+ gap 50))] #:when (equal? red (pixel p (+ left 20) y))) y))
  (define before (reds))
  (check-equal? (length before) 30)
  (define inner (text-view-edit-margin! (shown-view p) 'header 1)) (frame! p)
  (check-true (text-view? inner))
  (check-equal? (reds) before))
