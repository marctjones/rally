#lang racket/base
;; Lines with ends, corners and dashes of their own (rally #491), raised, lowered and struck runs of text (#492), and the line under text in
;; a colour of its own (#519): what is recorded of them, and that a picture shows it. The library's own tests (native/rally-skia) have the pixels.
(require rackunit racket/list racket/string
         (submod "../rally/private/drawing/gfx.rkt" checked) (submod "../rally/private/drawing/gfx.rkt" recording) "../rally/private/drawing/paint.rkt" "../rally/private/drawing/path.rkt" "../rally/private/drawing/picture.rkt"
         "../rally/private/drawing/font.rkt" (submod "../rally/private/drawing/shaped-text.rkt" checked) (submod "../rally/private/drawing/text-layout.rkt" checked)
         "../rally/private/drawing/text-style.rkt" "../rally/private/drawing/theme.rkt" "../rally/private/theme/default.rkt" "../rally/private/drawing/color.rkt"
         "../rally/private/base/geom.rkt" "../rally/private/base/text-lib.rkt" "../rally/private/mechanisms/text-flow.rkt" (only-in "../rally/private/paint-kit/text-flow.rkt" draw-flow-row!)
         "../rally/private/tree/text-decoration.rkt" "../rally/private/tree/text-span.rkt" "../rally/private/elements/text.rkt" "../rally/private/elements/grid-view.rkt" "../rally/private/mechanisms/grid-source.rkt"
         "../rally/private/runtime/display-list.rkt" "../rally/private/host/headless.rkt")

(define (record draw) (let ([g (recording-gfx (measure-gfx))]) (draw g) (recorded g)))
(define corner (path '((move 5 35) (line 20 5) (line 35 35))))
(define (picture draw [w 60] [h 40]) (render-picture w h (lambda (g) (fill-rect! g "white" 0 0 w h) (gfx-set-smoothing! g 'smoothed) (draw g))))
(define (pixels-in p)
  (define-values (w h bs) (picture-pixels p))
  (for*/list ([y (in-range h)] [x (in-range w)]) (define at (* 4 (+ x (* w y)))) (list x y (bytes-ref bs at) (bytes-ref bs (+ at 1)) (bytes-ref bs (+ at 2)))))
(define (dark? p) (< (+ (third p) (fourth p) (fifth p)) 300))
(define (red? p) (and (> (third p) (+ 60 (fourth p))) (> (third p) (+ 60 (fifth p)))))
;; the first and the last row of the pixels that are so
(define (rows ps so?) (let ([ys (map second (filter so? ps))]) (cons (apply min ys) (apply max ys))))

(test-case "a stroke that says nothing of its ends is as it was, and any other has a pen after it"
  (check-equal? (record (lambda (g) (stroke-line! g "red" 1 0 0 9 0) (stroke-line! g "red" 1 0 0 9 0 #:cap 'butt #:dash-offset 3)))
                (list (vector 'stroke-line "red" 1 0 0 9 0) (vector 'stroke-line "red" 1 0 0 9 0)))
  (check-equal? (record (lambda (g) (stroke-path! g "red" 2 corner 1 2 #:dash '(3 1 2) #:dash-offset 4 #:join 'round)))
                (list (vector 'stroke-path "red" 2 corner 1 2 (pen 'butt 'round 4 '(3 1 2 3 1 2) 4)))))

(test-case "lengths that are no dashes are refused"
  (for ([bad (list '() '(0 0) '(-1 2) '(+inf.0 1) 3)])
    (check-exn exn:fail:contract? (lambda () (record (lambda (g) (stroke-line! g "red" 1 0 0 9 0 #:dash bad)))) (format "~s" bad))))

(test-case "a dashed line has gaps, on whole pixels and between them, at any scale"
  (define (row mode scale)
    (define p (render-picture 40 10 #:scale scale (lambda (g) (fill-rect! g "white" 0 0 40 10) (gfx-set-smoothing! g mode) (stroke-line! g "black" 2 0 5 40 5 #:dash '(10 5)))))
    (for/list ([q (in-list (pixels-in p))] #:when (and (= (second q) (* 5 scale)) (dark? q))) (first q)))
  (for ([mode (in-list '(aligned smoothed unsmoothed))])
    (check-equal? (row mode 1) (append (range 0 10) (range 15 25) (range 30 40)) (format "~a" mode))
    (check-equal? (row mode 2) (append (range 0 20) (range 30 50) (range 60 80)) (format "~a" mode))))

(test-case "ends and corners show"
  (define (dark-pixels . more) (count dark? (pixels-in (picture (lambda (g) (keyword-apply stroke-path! '(#:cap #:join) more (list g "black" 8 corner 10 0)))))))
  (define-values (butt round square bevel) (values (dark-pixels 'butt 'miter) (dark-pixels 'round 'miter) (dark-pixels 'square 'miter) (dark-pixels 'butt 'bevel)))
  (check-true (< bevel butt round square)))

(test-case "a PDF takes them"
  (check-regexp-match #rx#"^%PDF"
    (write-pdf 60 40 (lambda (g) (stroke-path! g "black" 2 corner 0 0 #:dash '(4 2) #:cap 'round)
                       (draw-text-layout! g (lay-out-text (list (styled-run "x" (font #:size 12) "black" #:underline 'wavy #:underline-ink "red") (styled-run "2" (font #:size 12) "black" #:baseline 'raised))) 0 0)))))

;; ---- text ------------------------------------------------------------------------------------------

(define body (font #:size 20 #:family "Inter"))
(define (run s #:baseline [b 'normal] #:underline [u #f] #:ink [ink #f] #:strike? [strike? #f]) (styled-run s body "black" #:baseline b #:underline u #:underline-ink ink #:strike? strike?))
(define (shot . runs) (pixels-in (picture (lambda (g) (draw-text-layout! g (lay-out-text runs) 5 5)) 120 50)))

(test-case "what a run says of itself"
  (define r (run "a" #:baseline 'raised #:underline 'wavy #:ink "red" #:strike? #t))
  (check-equal? (list (styled-run-baseline r) (styled-run-underline r) (styled-run-underline? r) (styled-run-underline-ink r) (styled-run-strike? r)) '(raised wavy #t "red" #t))
  (check-equal? (styled-run "a" body "black" #:underline? #t) (styled-run "a" body "black" #:underline 'line))
  (check-false (styled-run-underline? (run "a")))
  (check-exn exn:fail:contract? (lambda () (styled-run "a" body "black" #:baseline 'up))))

(test-case "a raised run is smaller, stands higher and makes the line no higher; a number moves it by that much"
  (define (size . runs) (let ([l (lay-out-text runs)]) (list (text-layout-width l) (text-layout-height l))))
  (define plain (size (run "x2")))
  (define raised (size (run "x") (run "2" #:baseline 'raised)))
  (check-true (< (first raised) (first plain)))
  (check-= (second raised) (second plain) 0.01)
  (check-= (second (size (run "x") (run "2" #:baseline 9))) (+ 9 (second plain)) 0.01)
  (check-= (first (size (run "x") (run "2" #:baseline 9))) (first (size (run "x") (run "2"))) 0.1)
  ;; beside a level space, which gives the line its baseline
  (define-values (level up down)
    (apply values (for/list ([baseline (in-list '(normal raised lowered))]) (rows (shot (run " ") (run "H" #:baseline baseline)) dark?))))
  (check-true (< (cdr up) (cdr level) (cdr down)) (format "~s" (list level up down))))

(test-case "a tab, a wrapped line and a long text keep what their runs say"
  (define words (string-append* (make-list 9 "raised ")))
  (define l (lay-out-text (list (run words #:baseline 'raised #:strike? #t)) #:width 100))
  (check-true (> (length (text-layout-lines l)) 1))
  ;; one longer than Skia takes at once goes to it in pieces
  (define long (lay-out-text (list (run (make-string 40000 #\x) #:baseline 'raised))))
  (check-= (text-layout-width long) (* 40000 (/ (text-layout-width (lay-out-text (list (run (make-string 1000 #\x) #:baseline 'raised)))) 1000)) 200))

(test-case "a wave has its own colour, and one shaped text serves in every ink"
  (define (reds l) (count red? (pixels-in (picture (lambda (g) (draw-text-layout! g l 5 5)) 120 50))))
  (define l (lay-out-text (list (run "word" #:underline 'wavy #:ink "red"))))
  (check-true (> (reds l) 10))
  (define blue (text-layout-in-ink l "blue"))
  (check-= (reds blue) (reds l) 10)
  (check-true (> (count (lambda (p) (> (fifth p) (+ 100 (third p)))) (pixels-in (picture (lambda (g) (draw-text-layout! g blue 5 5)) 120 50))) 40)))

;; ---- the style error ------------------------------------------------------------------------------

(define error-ink (theme-color light-theme 'error))
(test-case "the style error keeps the text's colour in a label, a text and a cell, and has the wave in the theme's"
  (define style (theme-text-style light-theme 'error))
  (check-equal? (list (text-style-color style) (text-style-underline style) (text-style-underline-color style)) '(#f wavy error))
  ;; a label
  (define label (text (list "one " (text-span "wrod" 'error))))
  (define hl (make-headless label #:width 200 #:height 40 #:theme light-theme))
  (define said (flatten (element-display-list label)))
  (check-not-false (memq 'wavy said))
  (check-equal? (cadr (memq 'wavy said)) (string-downcase (color->hex error-ink)))
  ;; a text
  (define f (make-text-flow (string->rope "one wrod") #:theme light-theme #:font body #:ink "black" #:sources (list (decoration-set (list (style-range 4 8 'error))))))
  (define ops (record (lambda (g) (draw-flow-row! g f (flow-row-at f 0) 0 0))))
  (define waves (for/list ([op (in-list ops)] #:when (eq? (vector-ref op 0) 'fill-rect)) (vector-ref op 1)))
  (check-equal? (remove-duplicates waves) (list error-ink))
  ;; a cell
  (define g (grid-view #:source (grid-source #:rows (lambda () 1) #:columns (lambda () 1) #:cell (lambda (r c) "wrod") #:cell-style (lambda (r c) (cell-style #:text style)))))
  (define shown (make-headless g #:width 200 #:height 80 #:theme light-theme))
  (check-true (> (count red? (pixels-in (headless-picture shown))) 5)))

(test-case "a word that is a link and an error is a link with a wave"
  (define label (text (list (text-link "wrod" void 'error))))
  (make-headless label #:width 200 #:height 40 #:theme light-theme)
  (define said (flatten (element-display-list label)))
  (check-not-false (memq 'wavy said)))
