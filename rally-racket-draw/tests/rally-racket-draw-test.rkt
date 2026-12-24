#lang racket/base
;; Picts, plots and coloured code (#353).
(require racket/list rackunit (only-in pict filled-rectangle hline) (only-in plot/no-gui function)
         "../pict.rkt" "../plot.rkt" "../lang.rkt" "../../rally/main.rkt" "../../rally/draw.rkt" "../../rally/editor.rkt" "../../rally/test.rkt")

(define (pixel p x y)
  (define-values (w h bs) (picture-pixels p))
  (define i (* 4 (+ x (* y w))))
  (bytes->list (subbytes bs i (+ i 4))))

(test-case "a pict becomes a picture with as many pixels as asked for, and its bare lines take the colour given"
  (define p (pict->picture (filled-rectangle 10 6 #:color "red" #:draw-border? #f) #:scale 2))
  (check-equal? (call-with-values (lambda () (picture-size p)) list) '(10 6))
  (check-equal? (picture-scale p) 2)
  (check-equal? (pixel p 10 6) '(255 0 0 255))
  (check-equal? (take (pixel (pict->picture (hline 10 4) #:scale 4 #:color "#0000FF") 20 8) 3) '(0 0 255)))

(test-case "a pict made for the room is made again when the room changes"
  (define asked '())
  (define view (pict-view (lambda (w h) (set! asked (cons (list w h) asked)) (filled-rectangle w h)) #:grow 1))
  (define hl (make-headless (column view) #:width 100 #:height 50))
  (headless-paint-all! hl)
  (check-equal? (car asked) '(100 50))
  (headless-resize! hl 80 40)
  (headless-paint-all! hl)
  (check-equal? (car asked) '(80 40)))

(test-case "a plot is painted"
  (define hl (make-headless (plot-view (function sin -5 5) #:grow 1 #:name "A sine wave") #:width 200 #:height 150))
  (headless-paint-all! hl)
  (check-true (picture? (headless-picture hl))))

;; ---- coloured code ----------------------------------------------------------------------------------

(define (styles source t [from 0] [to (rope-length t)])
  (for/list ([d (in-list (source t from to))])
    (list (rope-ref-string t (decoration-from d) (decoration-to d)) (styled-style (decoration-spec d)))))

(define code "#lang racket/base\r\n;; a comment\r\n(define x \"a string\")\r\n")
(test-case "a module is coloured by its lexer, and a return is a place of its own"
  (define found (styles (lang-source) (string->rope code)))
  (check-not-false (member '(";; a comment" comment) (map (lambda (f) (list (regexp-replace #rx"[ \r]+$" (car f) "") (cadr f))) found)))
  (check-not-false (member '("\"a string\"" string) found)))

(test-case "after any edit a source says what a new one would"
  (define source (lang-source))
  (define body (apply string-append (for/list ([i 600]) (format "(define (f~a x) ; note ~a\n  (list x \"s~a\" #\\a 12))\n" i i i))))
  (define start (string->rope (string-append "#lang racket/base\n" body)))
  (for/fold ([t start]) ([edit (in-list '((9000 9000 "\"") (9000 9001 "") (20 20 "#|") (15000 15000 "|#") (20 22 "") (40 9000 "") (6 17 "scribble/base") (6 19 "racket/base")))])
    (define next (rope-replace t (first edit) (second edit) (third edit)))
    (define middle (quotient (rope-length next) 2))
    (check-equal? (styles source next middle (+ middle 500)) (styles (lang-source) next middle (+ middle 500)) (format "~s" edit))
    (check-equal? (styles source next) (styles (lang-source) next) (format "~s" edit))
    next))
