#lang racket/base
;; The gallery's page of drawing over a text (rally #351): arrows from where a name is bound to where it is used, which
;; follow scrolling, wrapping and folding, as DrRacket's Check Syntax arrows do.
(require racket/contract/base racket/list racket/math racket/string
         "page.rkt" "../../rally/main.rkt" "../../rally/editor.rkt" "../../rally/draw.rkt" (only-in "../../rally/test.rkt" headless-frame! headless-root) "../../rally/element.rkt")
(provide (contract-out [text-overlay-pages (listof page?)]))

(define name "total")
(define sample
  (string-join
   (append
    (list "(define total (+ price tax))"
          ""
          ";; The arrows start at the name's definition and end at each use of it."
          ";; A long line wraps, and the use at its end is found on whichever row it lands: (display (* 2 (+ 1 (- total 1))))"
          ";; A line that reads from right to left: שלום total עולם"
          "")
    (for/list ([i (in-range 1 40)]) (format "(note ~a \"scroll past these, and the arrows go with the text\")" i))
    (list "" "(display total)"))
   "\n"))
;; what the fold hides: the notes, from the end of the line before them to the end of the last one
(define fold-from (let ([m (regexp-match-positions #rx"\n[(]note 1 " sample)]) (caar m)))
(define fold-to (let ([m (regexp-match-positions #rx"\n\n[(]display" sample)]) (caar m)))

(define ink "#2f6fde")
;; A line from the middle of one rectangle to the middle of another, with a head at the second.
(define (draw-arrow! g a b)
  (define x0 (+ (rect-x a) (/ (rect-w a) 2))) (define y0 (+ (rect-y a) (rect-h a)))
  (define x1 (+ (rect-x b) (/ (rect-w b) 2))) (define y1 (if (< (rect-y b) (rect-y a)) (+ (rect-y b) (rect-h b)) (rect-y b)))
  (define len (max 1 (sqrt (+ (sqr (- x1 x0)) (sqr (- y1 y0))))))
  (define ux (/ (- x1 x0) len)) (define uy (/ (- y1 y0) len))
  (define bx (- x1 (* 7 ux))) (define by (- y1 (* 7 uy)))
  (stroke-line! g ink 1.5 x0 y0 bx by)
  (fill-path! g ink (path (list (list 'move x1 y1) (list 'line (+ bx (* 3.5 uy)) (- by (* 3.5 ux)))
                                (list 'line (- bx (* 3.5 uy)) (+ by (* 3.5 ux))) '(close)))
              0 0))

;; Where the name is in a text, each as (cons from to): the first is its definition.
(define (uses-in document) (text-find-all (editor-state-text document) name #:whole-word? #t))

(define (text-overlay-view)
  (define document (signal (text-document sample) #:equal? eq?))
  (define wrap? (signal #t))
  (define folded? (signal #f))
  ;; It reads the text, which the view paints again for, and asks the view where each use is now.
  (define (arrows g where)
    (define uses (uses-in (signal-peek document)))
    (when (pair? uses)
      (define from (where (car (car uses)) (cdr (car uses))))
      (for ([u (in-list (cdr uses))])
        (define to (where (car u) (cdr u)))
        (when (and (pair? from) (pair? to)) (draw-arrow! g (car from) (car to))))))
  (column #:gap 8 #:grow 1
          (row #:gap 12 #:align 'center
               (checkbox "Wrap long lines" #:key 'wrap #:checked? wrap? #:on-change (lambda (v) (signal-set! wrap? v)))
               (checkbox "Fold the notes" #:key 'fold #:checked? folded? #:on-change (lambda (v) (signal-set! folded? v))))
          (text-view document #:key 'view #:name "A program" #:grow 1 #:wrap? wrap? #:overlay arrows
                     #:decorations (signal-map (lambda (f?) (if f? (decoration-set (list (hide-range fold-from fold-to))) '())) folded?)
                     #:on-change (lambda (d tr) (signal-set! document d)))))

(define (rect-of v pos) (text-view-position-rect v pos))
(define last-use (car (last (regexp-match-positions* #rx"total" sample))))

(define text-overlay-page
  (page 'text-overlay "Drawing over a text" #:icon 'document
        #:about "Arrows from a name to its uses, drawn by the application over the text. They follow scrolling, wrapping and folding."
        #:view text-overlay-view
        #:checks
        (list
         (check "a position has a rectangle while its row is in view, and none after it is scrolled away"
                (lambda (hl el)
                  (define v (part el 'view))
                  (expect "the definition is in view" (and (rect-of v 8) #t) #t)
                  (expect "the last use is not" (rect-of v last-use) #f)
                  (text-view-scroll-to! v last-use) (headless-frame! hl)
                  (expect "the last use is in view" (and (rect-of v last-use) #t) #t)
                  (expect "the definition is not" (rect-of v 8) #f)))
         (check "the point of a position's rectangle is that position"
                (lambda (hl el)
                  (define v (part el 'view))
                  (define r (rect-of v 8))
                  (expect "back again" (text-view-position-at v (rect-x r) (+ (rect-y r) (/ (rect-h r) 2))) 8)))
         (check "a position in a fold has no rectangle, and the last use comes into view"
                (lambda (hl el)
                  (define v (part el 'view))
                  (click! hl (part el 'fold)) (headless-frame! hl)
                  (expect "folded away" (rect-of v (+ fold-from 10)) #f)
                  (expect "the last use is in view" (and (rect-of v last-use) #t) #t))))))

(define text-overlay-pages (list text-overlay-page))
