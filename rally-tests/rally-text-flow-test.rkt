#lang racket/base
;; A text laid out in rows (text-flow.rkt): wrapping in pieces, folds, replaced and virtual text, merged styles,
;; prefixes, and the caret over all of them (#123, #148). Expected places are orders, never pixel numbers.
(require rackunit racket/list racket/match racket/string "../rally/private/base/text-lib.rkt" "../rally/private/mechanisms/text-flow.rkt" (only-in "../rally/private/paint-kit/text-flow.rkt" draw-flow-row! draw-flow-cells!) "../rally/private/drawing/text-layout.rkt"
         "../rally/private/drawing/text-style.rkt" "../rally/private/drawing/font.rkt" (only-in "../rally/private/drawing/color.rkt" rgba) "../rally/private/tree/text-decoration.rkt" "../rally/private/theme/default.rkt" "../rally/private/host/headless.rkt"
         "../rally/private/base/geom.rkt" (only-in "../rally/private/drawing/paint.rkt" pen-dash pen-offset) "../rally/private/drawing/gfx.rkt" (submod "../rally/private/drawing/gfx.rkt" recording)
         "../rally/private/tree/element.rkt" (only-in "../rally/private/elements/text.rkt" text-type)
         (only-in "../rally/private/base/rich-text.rkt" rich-text rich-text-rope rich-text-properties insert-table merge-table-cells table-text
                  text-table-at text-table-from text-table-to text-table-cell-ref text-table-cell-from text-table-cell-break rich-text-change property-step text-table-cell-to text-table-cell-row text-table-cell-column))

(define plain (font #:size 14 #:family 'sans-serif))
(define (flow s #:width [w #f] . ds)
  (make-text-flow (if (string? s) (string->rope s) s) #:theme light-theme #:font plain #:ink "black" #:width w
                  #:sources (list (decoration-set ds))))
(define (rows f) (let loop ([r (flow-top-row f 0)]) (if r (cons r (loop (flow-row-after f r))) '())))
(define (row-list f) (for/list ([r (rows f)]) (cons (flow-row-start r) (flow-row-end r))))
(define (backwards f) (let loop ([r (flow-row-at f (rope-length (text-flow-text f)))] [out '()]) (if r (loop (flow-row-before f r) (cons r out)) out)))
;; the positions the caret passes from p until it stays
(define (walk f p side dir)
  (let loop ([p p] [side side] [n 0])
    (define-values (q s) (flow-move f p side dir))
    (cond [(> n 500) 'endless] [(and (= p q) (eq? side s)) '()]
          [else (define rest (loop q s (add1 n))) (if (pair? rest) (cons q rest) (if (null? rest) (list q) rest))])))

(test-case "rows follow the lines, an empty line and an empty text included"
  (check-equal? (row-list (flow "one\n\nthree")) '((0 . 3) (4 . 4) (5 . 10)))
  (check-equal? (row-list (flow "a\n")) '((0 . 1) (2 . 2)))
  (check-equal? (row-list (flow "")) '((0 . 0)))
  (check-equal? (row-list (flow "a\r\nb")) '((0 . 1) (3 . 4)) "a Windows line break")
  (check-equal? (map flow-row-start (backwards (flow "one\n\nthree"))) '(0 4 5)))

(define prose (string-join (for/list ([i 900]) (list-ref '("lorem" "ipsum" "dolor" "sit" "amet," "consectetur" "a") (modulo (* i i 7) 7))) " "))
(test-case "a long line wraps in pieces as it does whole, forwards and backwards"
  (define f (flow prose #:width 300))
  (define whole (lay-out-text (list (styled-run prose plain "black")) #:width 300))
  (check-equal? (map flow-row-start (rows f)) (map layout-line-from (text-layout-lines whole)))
  (check-equal? (map flow-row-start (backwards f)) (map flow-row-start (rows f)))
  (for ([p (in-range 0 (string-length prose) 97)])
    (define r (flow-row-at f p))
    (check-true (<= (flow-row-start r) p (flow-row-end r)))))

(test-case "a word divided at a soft hyphen shows it, in pieces as in a whole, and at each alignment (#762)"
  (define s (string-join (for/list ([i 300]) (list-ref '("im\u00ADpor\u00ADtant" "co\u00ADop\u00ADer\u00ADa\u00ADtion" "a") (modulo i 3))) " "))
  (define whole (text-layout-lines (lay-out-text (list (styled-run s plain "black")) #:width 130)))
  (define (divided? end) (and (< 0 end (string-length s)) (char=? #\u00AD (string-ref s (sub1 end)))))
  (check-true (> (count (lambda (l) (divided? (layout-line-to l))) whole) 20))
  (for ([align '(start center end justify)])
    (define f (flow s #:width 130 (line-decoration 0 #:align align)))
    (define rs (rows f))
    (check-equal? (map flow-row-start rs) (map layout-line-from whole))
    (for ([r rs] #:when (divided? (flow-row-end r)))
      (define e (flow-row-end r))
      ;; the hyphen has its width, and the row ends with it
      (define spans (flow-spans f r (sub1 e) e))
      (check-true (> (cdar spans) 2))
      (check-= (+ (caar spans) (cdar spans)) (flow-row-width r) 0.6)
      (check-true (<= (flow-row-width r) 130.6)))))

(test-case "a line of a million characters is cut, and its end is found at once"
  ;; what is allocated to find the end of a line of n characters: laying all of it out takes ten times as much for ten times n. The least
  ;; of a few tries, since what else Racket allocates meanwhile counts too, now and then more than the search itself
  (define (cost n)
    (define f (flow (make-string n #\x) #:width 400))
    (define before (current-memory-use 'cumulative))
    (check-equal? (flow-row-end (flow-row-at f n)) n)
    (- (current-memory-use 'cumulative) before))
  (void (cost 100000))   ; what is made once: fonts, and what is known of them
  (define (least n) (apply min (for/list ([_ 5]) (cost n))))
  (define-values (short long) (values (least 100000) (least 1000000)))
  (check-true (< long (* 4 short)) (format "100,000 characters: ~a bytes; 1,000,000: ~a" short long)))

(test-case "a fold hides its characters and its line breaks, and the caret passes it as nothing"
  (define f (flow "head\nbody\ntail\nend" (hide-range 4 14)))
  (check-equal? (row-list f) '((0 . 14) (15 . 18)))
  (check-equal? (flow-row-start (flow-row-at f 7)) 0)
  (check-equal? (flow-row-start (flow-row-before f (flow-row-at f 15))) 0)
  (check-equal? (flow-step f 14 'back) 3)
  (check-equal? (flow-step f 3 'forward) 4)
  (check-equal? (flow-step f 4 'forward) 15)
  (check-equal? (walk f 0 'after 'right) '(1 2 3 4 15 16 17 18))
  (check-equal? (length (walk f 18 'before 'left)) 8))

(test-case "replaced text is one step, and a click takes its nearer end"
  (define f (flow "see [image.png] here" (replace-range 4 15 "a picture")))
  (check-equal? (row-list f) '((0 . 20)))
  (check-equal? (flow-step f 4 'forward) 15)
  (check-equal? (flow-step f 15 'back) 4)
  (check-equal? (walk f 0 'after 'right) '(1 2 3 4 15 16 17 18 19 20))
  (define r (flow-row-at f 0))
  (define a (flow-caret-x f r 4)) (define b (flow-caret-x f r 15 'before))
  (check-true (> b (+ a 20)))
  (define (hit x) (let-values ([(p s) (flow-hit f r x)]) p))
  (check-equal? (hit (+ a (* 0.25 (- b a)))) 4)
  (check-equal? (hit (+ a (* 0.75 (- b a)))) 15))

(test-case "virtual text takes room and no step"
  (define f (flow "let x = 1" (virtual-text 5 ": int" #:style 'hint)))
  (check-equal? (walk f 0 'after 'right) '(1 2 3 4 5 6 7 8 9))
  (check-equal? (walk f 9 'before 'left) '(8 7 6 5 4 3 2 1 0))
  (define r (flow-row-at f 0))
  (check-true (> (- (flow-caret-x f r 5 'after) (flow-caret-x f r 5 'before)) 15))
  (check-true (> (flow-row-width r) (flow-row-width (flow-row-at (flow "let x = 1") 0)))))

(test-case "three styles over one word: each gives what it says, the highest priority where two disagree"
  (define styles
    (list (style-range 0 9 'link) (style-range 4 9 (text-style #:weight 'bold #:color "red") #:priority 5)
          (style-range 4 6 (text-style #:background "yellow" #:color "blue") #:priority 1)))
  (define f (apply flow "one three" styles))
  (define g (apply flow "one three" (reverse styles)))
  (check-equal? (flow-row-width (flow-row-at f 0)) (flow-row-width (flow-row-at g 0)) "the order given does not matter")
  (check-true (> (flow-row-width (flow-row-at f 0)) (flow-row-width (flow-row-at (flow "one three") 0))) "bold is wider"))

(test-case "a hanging prefix moves the wrapped rows and not the first"
  (define words (string-join (for/list ([i 30]) "word") " "))
  (define f (flow words #:width 200 (line-decoration 0 #:wrap-prefix 24)))
  (define rs (rows f))
  (check-true (> (length rs) 2))
  (check-equal? (for/list ([r rs]) (round (flow-caret-x f r (flow-row-start r)))) (cons 0.0 (for/list ([r (cdr rs)]) 24.0)))
  (check-true (for/and ([r rs]) (<= (flow-row-width r) 205))))

(test-case "further rows start under a place in the line, as wide as what is shown before it (#571)"
  (define words (string-join (for/list ([i 60]) "word") " "))
  (define (starts-of s count #:width [width 300] . more)
    (define f (apply flow s #:width width (line-decoration 0 #:wrap-prefix (wrap-under count)) more))
    (define rs (rows f))
    (check-true (> (length rs) 2))
    (define under (flow-caret-x f (car rs) count 'after))
    (for ([r (cdr rs)])
      (check-= (flow-caret-x f r (flow-row-start r)) under 0.6)
      (check-true (<= (flow-row-width r) (+ width 5))))
    under)
  (define plain (starts-of (string-append "10. " words) 4))
  (check-true (> plain (starts-of (string-append "1. " words) 3)))
  (check-true (> (starts-of (string-append "10. " words) 4 (style-range 0 3 (text-style #:size 2))) plain) "larger marks are wider")
  (check-true (> (starts-of (string-append "10. " words) 4 (replace-range 0 3 "[...........]")) plain) "what stands for them is what counts")
  (define hinted (flow (string-append "10. " words) #:width 300 (line-decoration 0 #:wrap-prefix (wrap-under 4)) (virtual-text 4 "hint" #:joins 'after)))
  (check-= (flow-caret-x hinted (cadr (rows hinted)) (flow-row-start (cadr (rows hinted)))) plain 0.6 "a hint before the first word is no mark")
  (starts-of (string-append "-\t" words) 2 (line-decoration 0 #:tab-stops '((40 start #f))))
  (starts-of (string-append "\u2022 " words) 2 (line-decoration 0 #:prefix "> " #:indent-start 10))
  (check-equal? (starts-of words 0) (starts-of words 0 (line-decoration 0)))
  (define long (string-append "10. " (string-join (for/list ([i 400]) "word") " ")))
  (starts-of long 4)      ; in every piece of a long line
  (define narrow (flow (string-append (make-string 40 #\-) " " words) #:width 100 (line-decoration 0 #:wrap-prefix (wrap-under 41))))
  (check-true (<= (flow-caret-x narrow (last (rows narrow)) (flow-row-start (last (rows narrow)))) 51) "half of the width is left for the words")
  ;; from the right
  (define rtl (flow (string-append "\u05D0. " (string-join (for/list ([i 60]) "\u05E9\u05DC\u05D5\u05DD") " ")) #:width 300 (line-decoration 0 #:wrap-prefix (wrap-under 3))))
  (define rs (rows rtl))
  (check-= (flow-caret-x rtl (cadr rs) (flow-row-start (cadr rs))) (flow-caret-x rtl (car rs) 3 'after) 0.6))

;; what the letters of a row cover, from the row's left: the least x and the greatest
(define (extent f r)
  (define spans (flow-spans f r (flow-row-start r) (flow-row-end r)))
  (values (apply min (map car spans)) (apply max (map (lambda (s) (+ (car s) (cdr s))) spans))))
(define latin (string-join (for/list ([i 30]) "word") " "))
(define hebrew (string-join (for/list ([i 30]) "\u05E9\u05DC\u05D5\u05DD") " "))

(test-case "each row of an aligned line stands at its start, its middle or its end or fills the width, in either direction"
  (for* ([s (list latin hebrew)] [align '(start center end justify)])
    (define rtl? (eq? s hebrew))
    (define f (flow s #:width 200 (line-decoration 0 #:align align)))
    (define rs (rows f))
    (check-true (> (length rs) 2))
    (check-equal? (map flow-row-start rs) (map flow-row-start (rows (flow s #:width 200))) "it wraps as it did")
    (for ([r rs])
      (define-values (left right) (extent f r))
      (define-values (before after) (if rtl? (values (- 200 right) left) (values left (- 200 right))))
      (define (say what) (format "~a ~a, row ~a" what align (flow-row-start r)))
      (case align
        [(center) (check-= before after 1 (say "as much on both sides"))]
        [(end) (check-= after 0 1 (say "at the end"))]
        [(justify) (check-= before 0 1 (say "at the start")) (unless (eq? r (last rs)) (check-= after 0 1 (say "and at the end")))]
        [else (check-= before 0 1 (say "at the start"))])
      (check-= (flow-row-left r) left 0.6 (say "its left"))
      (check-= (flow-row-width r) right 0.6 (say "its right")))))

(test-case "in an aligned line a click finds the caret, and the caret is at the letters"
  (for* ([s (list latin hebrew "abc \u05E9\u05DC\u05D5\u05DD de" "\u05E9\u05DC\u05D5\u05DD abc" "")] [align '(start center end justify)])
    (define f (flow s #:width 200 (line-decoration 0 #:align align)))
    (for ([p (in-range (add1 (string-length s)))])
      (define r (flow-row-at f p))
      (define x (flow-caret-x f r p))
      (define-values (q side) (flow-hit f r x))
      (check-= (flow-caret-x f r q side) x 0.6 (format "~a in ~s, ~a" p s align))
      (check-true (<= (- (flow-row-left r) 0.6) x (+ (flow-row-width r) 0.6)) (format "~a in ~s, ~a" p s align)))))

(test-case "only the last row of a justified line stops short, in a line of many pieces, an indent and a table's cell (#405)"
  (define (full? f r w) (define-values (left right) (extent f r)) (< (abs (- (- right left) w)) 1))
  (define f (flow prose #:width 300 (line-decoration 0 #:align 'justify)))
  (check-equal? (map flow-row-start (rows f)) (map flow-row-start (rows (flow prose #:width 300))) "it wraps as it did")
  (check-equal? (index-where (rows f) (lambda (r) (not (full? f r 300)))) (sub1 (length (rows f))))
  ;; each line of the text has a last row
  (define two (flow (string-append latin "\n" latin) #:width 200 (line-decoration 0 #:align 'justify) (line-decoration (add1 (string-length latin)) #:align 'justify)))
  (for ([r (rows two)]) (check-equal? (full? two r 200) (not (flow-row-last? r)) (format "row ~a" (flow-row-start r))))
  ;; the first row set in, and the others
  (define set-in (rows (flow latin #:width 200 (line-decoration 0 #:prefix 30 #:align 'justify))))
  (define g (flow latin #:width 200 (line-decoration 0 #:prefix 30 #:align 'justify)))
  (check-true (full? g (first set-in) 170))
  (check-true (full? g (second set-in) 200))
  ;; an image and a hint in the text move with its letters
  (define h (flow latin #:width 200 (virtual-text 7 "hint") (line-decoration 0 #:align 'justify)))
  (define b (flow-shown-bounds (car (flow-row-shown (flow-row-at h 7)))))
  (check-= (rect-x b) (flow-caret-x h (flow-row-at h 7) 7 'before) 0.6)
  (check-true (full? h (flow-row-at h 7) 200)))

(test-case "an indent is at the side a line starts on, and what hangs out of it too (#418)"
  (for ([s (list latin hebrew)])
    (define rtl? (eq? s hebrew))
    (define f (flow s #:width 200 (line-decoration 0 #:prefix "\u2022" #:wrap-prefix 18 #:indent-start 10 #:indent-end 30)))
    (define rs (rows f))
    (check-true (> (length rs) 2))
    (for ([r rs])
      (define-values (left right) (extent f r))
      (define-values (before after) (if rtl? (values (- 200 right) left) (values left (- 200 right))))
      ;; the bullet is narrower than the hang, so the first row's text starts where the others do
      (check-= before 28 1 (format "~a, row ~a" (if rtl? "Hebrew" "English") (flow-row-start r)))
      (check-true (>= after 24) (format "~a, row ~a" (if rtl? "Hebrew" "English") (flow-row-start r))))
    (for ([p (in-range (add1 (string-length s)))])
      (define r (flow-row-at f p))
      (define x (flow-caret-x f r p))
      (define-values (q side) (flow-hit f r x))
      (check-= (flow-caret-x f r q side) x 0.6))))

(test-case "what a rich text says of its paragraphs is the look of their lines (#363)"
  (define (put ps p . more) (for/fold ([ps ps]) ([kv more]) (property-set-put ps p (add1 p) (car kv) (cdr kv))))
  (define properties
    (put (put (put empty-property-set 3 '(align . center) '(space-before . 6) '(mine . 1)) 7 '(list-level . 2))
         11 '(indent-start . 40) '(indent-first . -10) '(indent-end . 5)))
  (define looks (for/hash ([d ((paragraph-source properties) (string->rope "one\ntwo\nsix\nten") 0 15)])
                  (values (decoration-from d) (decoration-spec d))))
  (check-equal? (sort (hash-keys looks) <) '(0 4 8) "the last line has no break, and so no attributes")
  (check-equal? (line-look-align (hash-ref looks 0)) 'center)
  (check-equal? (line-look-space-before (hash-ref looks 0)) 6)
  (check-equal? (line-look-prefix (hash-ref looks 4)) "\u2022")
  (check-equal? (map (lambda (get) (get (hash-ref looks 8))) (list line-look-indent-start line-look-prefix line-look-wrap-prefix line-look-indent-end))
                '(30 0 10 5)))

(test-case "an empty line has its caret where its first letter would be"
  (define (caret align) (define f (flow "" #:width 200 (line-decoration 0 #:align align))) (flow-caret-x f (flow-row-at f 0) 0))
  (check-= (caret 'start) 0 0.01) (check-= (caret 'center) 100 0.01) (check-= (caret 'end) 200 0.01))

(test-case "a line is aligned in what its indent leaves, and not at all without a width"
  (define f (flow "word" #:width 200 (line-decoration 0 #:prefix 40 #:wrap-prefix 40 #:align 'center)))
  (define-values (left right) (extent f (flow-row-at f 0)))
  (check-= (+ left right) 240 1)
  (define first-only (flow "word" #:width 200 (line-decoration 0 #:prefix 40 #:align 'end)))
  (define-values (_l end) (extent first-only (flow-row-at first-only 0)))
  (check-= end 200 1)
  (define unwrapped (flow "word" (line-decoration 0 #:align 'end)))
  (check-= (flow-caret-x unwrapped (flow-row-at unwrapped 0) 0) 0 0.01))

(test-case "what an aligned row shows that is not in the text is where its letters leave room"
  (define f (flow "let x = 1" #:width 300 (virtual-text 5 ": int") (line-decoration 0 #:align 'end)))
  (define r (flow-row-at f 0))
  (define b (flow-shown-bounds (car (flow-row-shown r))))
  (check-= (rect-x b) (flow-caret-x f r 5 'before) 0.6)
  (check-= (+ (rect-x b) (rect-w b)) (flow-caret-x f r 5 'after) 0.6))

(test-case "space above a line's first row and below its last, apart from the height of their lines"
  (define s (string-append latin "\nnext"))
  (define plain-rows (rows (flow s #:width 200)))
  (define f (flow s #:width 200 (line-decoration 0 #:space-before 12 #:space-after 7.5)))
  (define rs (rows f))
  (define n (- (length rs) 1))   ; the last row is the next line's
  (check-equal? (map flow-row-space-before rs) (cons 12 (for/list ([_ n]) 0)))
  (check-equal? (map inexact->exact (map flow-row-space-after rs)) (append (for/list ([_ (sub1 n)]) 0) '(8 0)) "whole pixels")
  (for ([r rs] [q plain-rows])
    (check-= (flow-row-line-height r) (flow-row-height q) 0.01)
    (check-= (flow-row-height r) (+ (flow-row-height q) (flow-row-space-before r) (flow-row-space-after r)) 0.01)
    (check-= (flow-row-baseline r) (+ (flow-row-space-before r) (flow-row-baseline q)) 0.01))
  ;; a line of one row has both
  (define one (flow "a" (line-decoration 0 #:space-before 3 #:space-after 4)))
  (check-equal? (flow-row-space-before (flow-row-at one 0)) 3)
  (check-equal? (flow-row-space-after (flow-row-at one 0)) 4))

(test-case "a line of many pieces has its look in all of them, and its space only at its ends"
  (define f (flow (string-append prose "\nend") #:width 300 (line-decoration 0 #:align 'end #:wrap-prefix 24 #:space-before 5 #:space-after 6)))
  (define rs (rows f))
  (define own (reverse (cdr (reverse rs))))
  (for ([r own])
    (define-values (_left right) (extent f r))
    (check-= right 300 1 (format "row ~a" (flow-row-start r))))
  (check-equal? (filter positive? (map flow-row-space-before rs)) '(5))
  (check-equal? (flow-row-space-before (first rs)) 5)
  (check-equal? (filter positive? (map flow-row-space-after rs)) '(6))
  (check-equal? (flow-row-space-after (last own)) 6))

(test-case "right-to-left lines, and the caret through mixed text over two lines"
  (define s "abc \u05E9\u05DC\u05D5\u05DD de\n\u05E9\u05DC\u05D5\u05DD x")
  (define f (flow s))
  (define (steps p side dir n)
    (for/fold ([out '()] [p p] [side side] #:result (reverse out)) ([_ n]) (define-values (q t) (flow-move f p side dir)) (values (cons q out) q t)))
  ;; Right goes through the first line and on to the second, whose text then runs to the left
  (define first (steps 0 'after 'right 12))
  (check-equal? (last first) 12)
  (check-equal? (length (remove-duplicates first)) 11 "every place once, but for the one where the directions meet")
  (check-equal? (length (remove-duplicates (steps 12 'after 'left 6))) 5)
  (check-true (> (flow-caret-x f (flow-row-at f 12) 12) (flow-caret-x f (flow-row-at f 12) 15)))
  (check-equal? (length (flow-spans f (flow-row-at f 0) 2 6)) 2))

(test-case "a source is asked about what is laid out only"
  (define asked '())
  (define t (string->rope (string-join (for/list ([i 5000]) "line") "\n")))
  (define f (make-text-flow t #:theme light-theme #:font plain #:ink "black"
                            #:sources (list (lambda (t from to) (set! asked (cons from asked)) ((line-number-source) t from to)))))
  (define r (flow-row-at f 10000))
  (check-equal? (map gutter-mark-text (row-look-gutter (flow-row-look r))) '("2001"))
  (check-true (andmap (lambda (a) (<= 9000 a 10010)) asked) "from no further than a block of text away")
  (check-equal? asked (remove-duplicates asked) "once"))

(test-case "a line that reads from the right starts at the right edge when it wraps"
  (define f (flow "\u05E9\u05DC\u05D5\u05DD x" #:width 300))
  (define r (flow-row-at f 0))
  (check-true (> (flow-caret-x f r 0) 295))
  (check-true (< 200 (flow-caret-x f r 6) (flow-caret-x f r 4))))

(test-case "text after a tab lines up at the next stop, eight spaces from the last, in either direction"
  (define stop (flow-row-width (flow-row-at (flow "        x") 0)))
  (define x (flow-row-width (flow-row-at (flow "x") 0)))
  (define f (flow "a\tx\nb\tx\n\t\tx\na\t\tx\n\u05E9\tx\t"))
  (define rs (rows f))
  (define (to-x row p) (flow-caret-x f (list-ref rs row) (+ p (flow-row-start (list-ref rs row)))))
  (check-= (to-x 0 2) (- stop x) 0.05)
  (check-= (to-x 1 2) (to-x 0 2) 0.05)
  (check-= (to-x 2 1) (to-x 0 2) 0.05)
  (check-= (to-x 2 2) (* 2 (to-x 0 2)) 0.05)
  (check-= (to-x 3 3) (to-x 2 2) 0.05)
  ;; right-to-left, from the right; the tab the line ends in counts
  (check-= (flow-row-width (list-ref rs 4)) (* 2 (to-x 0 2)) 0.05)
  ;; where it wraps, each line has stops of its own
  (define wrapped (flow "aaaa bbbb cccc\tx" #:width 80))
  (define r (last (rows wrapped)))
  (check-true (> (flow-row-start r) 0))
  (define at (/ (flow-caret-x wrapped r 15) (to-x 0 2)))
  (check-= at (round at) 0.01))

(test-case "a click finds the caret where letters of two runs overlap (#662)"
  (define s "\u200D👨\r\u200D\t\tس\r👨\t\u200D👨 a")
  (define f (flow s #:width 200 (style-range 7 14 'heading) (line-decoration 0 #:wrap-prefix 12)))
  (for* ([p (add1 (string-length s))] [side '(after before)])
    (define r (flow-row-at f p side))
    (define x (flow-caret-x f r p side))
    (define-values (q q-side) (flow-hit f r x))
    (check-= (flow-caret-x f r q q-side) x 0.01 (format "~a, ~a" p side))))

(test-case "any text, any decorations: rows cover the text in order both ways, and a click finds the caret"
  (random-seed 149)
  (define alphabet (vector #\a #\b #\space #\space #\newline #\tab #\u05E9 #\u0633 #\u0301 #\U0001F468 #\u200D #\日 #\return))
  (for ([_ 250])
    (define n (random 60))
    (define s (build-string n (lambda (i) (vector-ref alphabet (random (vector-length alphabet))))))
    (define (range) (define a (random (add1 n))) (define b (random (add1 n))) (values (min a b) (max a b)))
    (define ds
      (filter values
              (for/list ([_ (random 6)])
                (define-values (a b) (range))
                (case (random 5)
                  [(0) (and (< a b) (hide-range a b))] [(1) (and (< a b) (replace-range a b "[...]"))] [(2) (virtual-text a "hint" #:joins (if (zero? (random 2)) 'before 'after))]
                  [(3) (and (< a b) (style-range a b 'heading #:priority (random 3)))] [else (line-decoration a #:prefix "> " #:wrap-prefix (if (even? a) 12 (wrap-under 3)) #:align (list-ref '(start center end justify) (random 4))
                                             #:space-before (random 9) #:space-after (random 9))]))))
    (define f (apply flow s ds #:width (list-ref '(#f 60 200) (random 3))))
    (define rs (rows f))
    (define (say what) (format "~a: ~s ~s" what s ds))
    (check-equal? (flow-row-start (car rs)) 0 (say "start"))
    (check-equal? (flow-row-end (last rs)) n (say "end"))
    (for ([a rs] [b (cdr rs)])
      (check-true (<= (flow-row-start a) (flow-row-end a) (flow-row-start b)) (say "order"))
      (check-not-false (member (substring s (flow-row-end a) (flow-row-start b)) (quote ("" "\n" "\r\n"))) (say "nothing left out")))
    (check-equal? (map flow-row-start (backwards f)) (map flow-row-start rs) (say "backwards"))
    (for ([p (add1 n)] #:when (= p (grapheme-floor s p)))
      (define r (flow-row-at f p))
      (check-true (<= (flow-row-start r) p (flow-row-end r)) (say (format "row of ~a" p)))
      (define x (flow-caret-x f r p))
      (define-values (q side) (flow-hit f r x))
      (check-= (flow-caret-x f r q side) x 0.6 (say (format "click at ~a" p))))
    ;; a step in reading order always gets on, and gets to the end
    (define (steps p dir) (if (= p (if (eq? dir 'forward) n 0)) '() (let ([q (flow-step f p dir)]) (cons q (if (= p q) '(stuck) (steps q dir))))))
    (for ([dir '(forward back)] [start (list 0 n)] [before? (list < >)])
      (define path (cons start (steps start dir)))
      (check-false (memq 'stuck path) (say dir))
      (check-true (or (= n 0) (apply before? path)) (say dir)))
    ;; in one line, the arrows end at its edges
    (unless (regexp-match? #rx"\n" s)
      (for ([dir '(left right)]) (check-true (list? (walk f (random (add1 n)) 'after dir)) (say dir))))))

(test-case "a background or a line that goes on under other styles is drawn as one rectangle"
  (define marked (text-style #:background "yellow" #:underline 'line))
  (define (fills . ds)
    (define f (apply flow "keyword and string" ds))
    (define g (recording-gfx (measure-gfx)))
    (draw-flow-row! g f (flow-row-at f 0) 0 0)
    (for/list ([op (in-list (recorded g))] #:when (eq? (vector-ref op 0) 'fill-rect)) op))
  (define plain (fills (style-range 2 16 marked)))
  (check-equal? (length plain) 2 "its background and its underline")
  (define over (fills (style-range 2 16 marked) (style-range 0 7 (text-style #:strike 'line)) (style-range 12 18 (text-style #:strike 'line))))
  (check-equal? (filter (lambda (op) (member op plain)) over) plain)
  (check-equal? (length over) 4 "two lines through it")
  (check-equal? (length (fills (style-range 2 8 marked) (style-range 9 16 marked))) 4 "a gap is left"))

(test-case "a stretch of a left-to-right line, found by halving, is what looking at every letter finds"
  (define l (lay-out-text (list (styled-run "office waffle \u00e9 e\u0301 end of it" plain "black")) #:width 90))
  (define n (string-length (text-layout-text l)))
  (for* ([a (in-range n)] [b (in-range (add1 a) (add1 n))])
    (check-equal? (text-layout-selection l a b)
                  (append* (for/list ([ln (in-list (text-layout-lines l))])
                             (define met (for/list ([c (in-vector (layout-line-clusters ln))] #:when (and (< (cluster-from c) b) (> (cluster-to c) a))) c))
                             (if (null? met) '()
                                 (let ([x (cluster-x (first met))] [end (+ (cluster-x (last met)) (cluster-w (last met)))])
                                   (list (rect x (layout-line-top ln) (- end x) (layout-line-height ln)))))))
                  (format "~a to ~a" a b))))

(test-case "a search's matches in view, a match that starts before what is asked about included, and little read of a long line"
  (define (marked s str from to)
    (sort (map (lambda (d) (cons (decoration-from d) (decoration-to d))) ((search-source s) (string->rope str) from to)) < #:key car))
  (check-equal? (marked (text-search "ab") "ab x ab\nab" 1 6) '((0 . 2) (5 . 7)))
  (check-equal? (marked (text-search "b\nc") "ab\ncd" 3 5) '((1 . 4)))
  (check-equal? (marked (text-search "^a+" #:regexp? #t) "aaaa a" 3 6) '((0 . 4)))
  (check-equal? (marked (text-search "(" #:regexp? #t) "((" 0 2) '())
  (check-equal? (marked (text-search "ab") (string-append (make-string 1000000 #\x) "ab" (make-string 1000000 #\x)) 999999 1000001) '((1000000 . 1000002))))

;; ---- tables (#363) -------------------------------------------------------------------------------------

;; "above", a table and "below". merged: two places in it, as (row column), whose cells become one
;; says: (list row column key value) each, for a cell's break
(define (with-table cells #:widths [widths #f] #:merged [merged #f] #:lines [lines #f] #:margins [margins #f] #:heights [heights '()] #:indent [indent #f] #:align [align #f]
                    #:says [says '()])
  (define d0 (rich-text (string->rope "above\nbelow") empty-property-set))
  (define (step d command . args) (define-values (c _sel) (apply command d args)) (define-values (d* _back) (change-apply c d)) d*)
  (define (said d)
    (define (steps) (for/list ([s (in-list says)]) (let ([at (text-table-cell-break (text-table-cell-ref (text-table-at d 6) (first s) (second s)))]) (property-step at (add1 at) (third s) (fourth s)))))
    (if (null? says) d (let-values ([(d* _back) (change-apply (rich-text-change (changes-empty (rope-length (rich-text-rope d))) (steps)) d)]) d*)))
  (define d (said (step d0 insert-table 6 (table-text cells #:column-widths widths #:lines lines #:margins margins #:row-heights heights #:indent indent #:align align))))
  (define (at place) (text-table-cell-from (apply text-table-cell-ref (text-table-at d 6) place)))
  (if merged (step d merge-table-cells (at (first merged)) (at (second merged))) d))
(define (table-flow d #:width [w 400])
  (make-text-flow (rich-text-rope d) #:theme light-theme #:font plain #:ink "black" #:width w #:properties (rich-text-properties d)))
(define (cell-in d r c) (text-table-cell-ref (text-table-at d 6) r c))
(define nine '(("a" "b" "c") ("d" "e" "f") ("g" "h" "i")))

(test-case "a table is a row for each of its own, between the lines above and below it"
  (define d (with-table nine))
  (define f (table-flow d))
  (check-equal? (map flow-line? (rows f)) '(#t #f #f #f #t))
  (check-equal? (map flow-row-start (backwards f)) (map flow-row-start (rows f)))
  (define cells (flow-row-cells (second (rows f))))
  (check-equal? (length cells) 3)
  (for ([a (in-list cells)] [b (in-list (cdr cells))])
    (check-= (+ (rect-x (flow-cell-bounds a)) (rect-w (flow-cell-bounds a))) (rect-x (flow-cell-bounds b)) 0.01 "side by side")))

;; the rectangles that a table's rows are drawn with, each (list color x y w h), from the table's corner
(define (cell-lines f #:guide [guide #f] #:dashes? [dashes? #f])
  (define g (recording-gfx (measure-gfx)))
  (for/fold ([y 0]) ([r (in-list (rows f))] #:unless (flow-line? r)) (draw-flow-cells! g f r 0 y #:line "black" #:guide guide) (+ y (flow-row-height r)))
  (append (for/list ([op (in-list (recorded g))] #:when (eq? (vector-ref op 0) 'fill-rect)) (cdr (vector->list op)))
          (if dashes? (append* (for/list ([op (in-list (recorded g))]) (match op [(vector 'stroke-line color width x0 y0 x1 y1 pen) (dashes-of color width x0 y0 x1 y1 pen)] [_ '()]))) '())))
;; the same for a line in dashes, that goes across or down
(define (dashes-of color width x0 y0 x1 y1 p)
  (define-values (on off) (apply values (pen-dash p)))
  (define across? (= y0 y1))
  (define-values (from to side) (if across? (values x0 x1 (- y0 (/ width 2))) (values y0 y1 (- x0 (/ width 2)))))
  (for*/list ([at (in-range (- from (let ([o (pen-offset p)] [period (+ on off)]) (- o (* period (floor (/ o period)))))) to (+ on off))]
              [a (in-value (max from at))] [b (in-value (min to (+ at on)))] #:when (> b a))
    (if across? (list color a side (- b a) width) (list color side a width (- b a)))))
(define (table-height f) (for/sum ([r (in-list (rows f))] #:unless (flow-line? r)) (flow-row-height r)))
(define four '(("a" "b") ("c" "d")))
(test-case "a table's own lines are drawn, each side in its width and color, and nothing where it has none (#532)"
  (define (colors ops) (remove-duplicates (map car ops)))
  (check-equal? (length (cell-lines (table-flow (with-table four)))) 12 "one that says nothing has thin ones around every cell")
  (check-equal? (cell-lines (table-flow (with-table four #:lines '(none none)))) '())
  (check-equal? (colors (cell-lines (table-flow (with-table four #:lines '(none none))) #:guide "gray")) '("gray") "a faint line for who edits it")
  (define outside (cell-lines (table-flow (with-table four #:lines '((3 "#ff0000") none)))))
  (check-equal? (colors outside) (list (rgba 255 0 0 1.0)))
  (check-true (for/and ([op outside]) (= (min (fourth op) (fifth op)) 3)) "as wide as it says")
  (check-equal? (length outside) 8 "two for each side")
  (define across (cell-lines (table-flow (with-table four #:lines '(none 2)))))
  (check-equal? (colors across) '("black") "a line with no color has the view's"))

(test-case "a cell's margins move its text and make its row as high as they ask"
  (define (first-cell margins) (define f (table-flow (with-table four #:lines '(none none) #:margins margins))) (values (table-height f) (flow-x-at f 6 'after)))
  (define-values (h x) (first-cell '(0 0 0 0)))
  (define-values (high right) (first-cell '(10 4 5 20)))
  (check-= high (+ h (* 2 15)) 0.01)
  (check-= right (+ x 20) 0.01)
  (define-values (as-ever _x) (let ([f (table-flow (with-table four))]) (values (table-height f) 0)))
  (define-values (usual _x2) (first-cell '(3 6 3 6)))
  (check-true (<= usual as-ever)))

;; ---- heights, places, margins and lines of a table (#628) ----------------------------------------------------------

(define none '(none none))
(define (table-rows-of f) (filter (lambda (r) (not (flow-line? r))) (rows f)))
;; where the first line of the cell that starts at a place in the text is, from its row's top
(define (line-y f d r c) (flow-place-y (flow-place-at f (text-table-cell-from (cell-in d r c)))))

(test-case "a row is as high as it says at least, or exactly, and what does not fit is out of it (#628)"
  (define (heights cells said #:zoom [zoom 1])
    (define d (with-table cells #:lines none #:margins '(0 0 0 0) #:heights said))
    (define f (make-text-flow (rich-text-rope d) #:theme light-theme #:font plain #:ink "black" #:width 400 #:zoom zoom #:properties (rich-text-properties d)))
    (map flow-row-height (table-rows-of f)))
  (define line (first (heights four '())))
  (check-equal? (heights four '(50)) (list 50.0 line))
  (check-equal? (heights four '(50) #:zoom 2) (list 100.0 (second (heights four '() #:zoom 2))))
  (check-equal? (heights '(("a\nb\nc" "d") ("e" "f")) '(5 (exactly 10))) (list (* 3 line) 10))
  (define d (with-table '(("a\nb\nc\nd" "x")) #:lines none #:margins '(0 0 0 0) #:heights (list (list 'exactly (+ line 5)))))
  (define f (table-flow d))
  (check-equal? (length (flow-row-places f (first (table-rows-of f)))) 3 "two lines of the first cell show, the second in part, and the other cell's")
  (check-= (flow-row-height (flow-row-at f 6)) (+ line 5) 0.01)
  (check-equal? (map flow-row-height (table-rows-of (table-flow (with-table four #:lines '(4 2) #:heights '((exactly 30) (exactly 30)))))) '(30 34) "from line to line; the last one's is below it"))

(test-case "the words of a high cell stand at its top, in its middle or at its bottom (#628)"
  (define d (with-table '(("a" "b" "c") ("d" "e" "f")) #:lines none #:margins '(4 0 6 0) #:heights '(100) #:says '((0 1 vertical-align center) (0 2 vertical-align bottom))))
  (define f (table-flow d))
  (define line (- (flow-row-height (second (table-rows-of f))) 10))
  (check-equal? (line-y f d 0 0) 4)
  (check-= (line-y f d 0 1) (+ 4 (/ (- 90 line) 2)) 0.5)
  (check-= (line-y f d 0 2) (- 94 line) 0.01)
  (check-equal? (flow-place-line (flow-place-in f (first (table-rows-of f)) 390 0)) (flow-place-line (flow-place-at f (text-table-cell-from (cell-in d 0 2)))) "a press above them is in them")
  ;; over the rows that a merged cell takes
  (define merged (with-table '(("a" "b" "c") ("" "e" "f") ("" "h" "i")) #:merged '((0 0) (2 0)) #:lines none #:margins '(0 0 0 0) #:says '((0 0 vertical-align bottom))))
  (define g (table-flow merged))
  (define p (flow-place-at g (text-table-cell-from (cell-in merged 0 0))))
  (check-true (> (flow-row-index (flow-place-row p)) 0) "further down than its first row")
  ;; one that is too high for its row starts at the top
  (define full (with-table '(("a\nb\nc" "x")) #:lines none #:margins '(0 0 0 0) #:heights '((exactly 20)) #:says '((0 0 vertical-align bottom))))
  (check-equal? (line-y (table-flow full) full 0 0) 0))

(test-case "a cell has margins of its own (#628)"
  (define d (with-table four #:lines none #:margins '(1 1 1 1) #:says '((0 0 cell-margins (10 0 5 30)))))
  (define f (table-flow d))
  (check-equal? (map (lambda (r) (- (flow-row-height r) (flow-row-line-height (flow-place-line (car (flow-row-places f r)))))) (table-rows-of f)) '(15.0 2.0))
  (check-= (flow-x-at f 6 (quote after)) 30 0.01)
  (check-equal? (line-y f d 0 1) 1))

(test-case "a table starts further in, or before the text, or stands in the middle or at the end (#628)"
  (define (at cells #:indent [indent #f] #:align [align #f] #:widths [widths '(100 60)])
    (define f (table-flow (with-table cells #:lines none #:widths widths #:indent indent #:align align)))
    (define r (first (table-rows-of f)))
    (append (map (lambda (c) (rect-x (flow-cell-bounds c))) (flow-row-cells r)) (list (flow-row-right r))))
  (check-equal? (at four) '(0 100 160))
  (check-equal? (at four #:indent 25) '(25 125 185))
  (check-equal? (at four #:indent -10) '(-10 90 150))
  (check-equal? (at four #:align 'center) '(120 220 280))
  (check-equal? (at four #:align 'end #:indent 25) '(240 340 400) "without an indent")
  (check-equal? (at four #:indent 40 #:widths '(#f #f)) '(40 220 400) "what is left is shared")
  (check-equal? (at four #:align 'center #:widths '(600 200)) '(0 300 400))
  (check-equal? (at '(("\u05d0" "b")) #:indent 25) '(275 215 375) "from the right, where such a table starts"))

(test-case "a table's lines are double, dashed or dotted, and a double one's gap goes on around its corners (#628)"
  (define (pixels lines w h)    ; the ones that a table's lines cover, as (x . y)
    (define d (with-table four #:lines lines #:widths '(20 20) #:heights '((exactly 20) (exactly 20)) #:margins '(0 0 0 0)))
    (for*/hash ([op (in-list (cell-lines (table-flow d) #:dashes? #t))] [x (in-range (second op) (+ (second op) (fourth op)))] [y (in-range (third op) (+ (third op) (fifth op)))]) (values (cons x y) #t)))
  (define (row-of covered y [n 46]) (list->string (for/list ([x n]) (if (hash-ref covered (cons x y) #f) #\# #\.))))
  (define double (pixels '((3 #f double) (3 #f double)) 46 46))
  (check-equal? (row-of double 0) "###########################################...")
  (check-equal? (row-of double 1) "#.........................................#...")
  (check-equal? (row-of double 2) "#.###################.###################.#...")
  (check-equal? (row-of double 10) "#.#.................#.#.................#.#...")
  (check-equal? (row-of double 21) "#.........................................#..." "where two cross, their gaps do")
  (check-equal? (row-of (pixels '((3 #f double) (1 #f solid)) 46 46) 1) "#.........................................#...")
  (check-equal? (row-of (pixels '((1 #f dotted) none) 46 46) 0) "#.#.#.#.#.#.#.#.#.#.#.#.#.#.#.#.#.#.#.#.#.....")
  (check-equal? (row-of (pixels '((1 #f dashed) none) 46 46) 0) "###..###..###..###..###..###..###..###..#....." "neighbours' lines are one")
  (check-equal? (hash-count (pixels '((2 #f double) none) 46 46)) (hash-count (pixels '((3 #f double) none) 46 46)) "no thinner than its two lines and what is between them"))

(test-case "a table that one flow of a text read is read by no other, whichever of them was made first (#529)"
  (define f (table-flow (with-table nine)))
  (define-values (one other) (values (flow-afresh f) (flow-afresh f)))
  (define t (flow-table-at one 6))
  (check-equal? (text-table-row-count t) 3)
  (for ([g (list other f (flow-afresh f))]) (check-eq? (flow-table-at g 6) t)))

(test-case "a justified paragraph in a cell fills the cell's width (#405)"
  (define d (with-table (list (list latin "b") (list "c" "d"))))
  (define at (text-table-cell-from (cell-in d 0 0)))
  (define (lines-of align)
    (define f (make-text-flow (rich-text-rope d) #:theme light-theme #:font plain #:ink "black" #:width 400 #:properties (rich-text-properties d)
                              #:sources (list (decoration-set (list (line-decoration at #:align align))))))
    (for/list ([p (in-list (flow-row-places f (second (rows f))))] #:when (equal? (text-table-cell-from (flow-place-cell p)) at))
      (define-values (left right) (extent f (flow-place-line p)))
      (cons left right)))
  (define (near? a b) (< (abs (- a b)) 1))
  (define at-start (lines-of 'start)) (define at-end (lines-of 'end)) (define justified (lines-of 'justify))
  (check-true (> (length justified) 2))
  (check-true (andmap near? (map car justified) (map car at-start)))
  (check-true (andmap near? (map cdr (drop-right justified 1)) (map cdr (drop-right at-end 1))))
  (check-true (near? (cdr (last justified)) (cdr (last at-start)))))

(test-case "columns have the widths that are said, the others share the rest, and all fit"
  (define (widths d w) (map (lambda (c) (rect-w (flow-cell-bounds c))) (flow-row-cells (second (rows (table-flow d #:width w))))))
  (define said (widths (with-table nine #:widths '(100 #f #f)) 401))
  (check-= (first said) 100 1) (check-= (second said) 150 1) (check-= (third said) 150 1)
  (define tight (widths (with-table nine #:widths '(400 200 200)) 201))
  (check-= (apply + tight) 200 2) (check-= (first tight) 100 1)
  (check-true (andmap positive? (widths (with-table nine) #f)) "without wrapping"))

(test-case "a cell's text wraps in the cell, and makes its row higher and no other"
  (define long "words that take more than one line in a cell this narrow")
  (define f (table-flow (with-table (list (list "a" "b") (list long "d"))) #:width 200))
  (define-values (short tall) (values (second (rows f)) (third (rows f))))
  (check-true (> (flow-row-height tall) (* 2 (flow-row-height short))))
  (define places (flow-row-places f tall))
  (check-true (> (length places) 3))
  (for ([p (in-list places)])
    (check-true (<= 0 (flow-place-y p) (+ (flow-place-y p) (flow-row-height (flow-place-line p))) (flow-row-height tall)))))

(test-case "a cell that starts with something as wide as the cell has its row too, and one goes up to it (#619)"
  (define d (with-table '(("a" "b"))))
  (define at (text-table-cell-from (cell-in d 0 0)))
  (define f (make-text-flow (rich-text-rope d) #:theme light-theme #:font plain #:ink "black" #:width 120 #:properties (rich-text-properties d)
                            #:view-size (lambda (v) (values 1000 20))
                            #:sources (list (decoration-set (list (virtual-text at (inline-view (inputs text-type #:key 'wide "wide"))))))))
  (define r (second (rows f)))
  (define places (filter (lambda (p) (equal? at (text-table-cell-from (flow-place-cell p)))) (flow-row-places f r)))
  (check-equal? (length places) 2 "the element's line and the letter's")
  (check-equal? (flow-place-y (flow-place-beside f (second places) 0 'up)) (flow-place-y (first places)))
  (check-false (flow-line? (flow-place-row (flow-place-beside f (first places) 0 'down)))))

(test-case "a merged cell is over the columns and the rows it covers, and its lines are in the rows they stand in"
  (define d (with-table nine #:merged '((0 0) (1 1))))
  (define f (table-flow d))
  (define-values (one two) (values (second (rows f)) (third (rows f))))
  (define big (cell-in d 0 0))
  (check-equal? (map flow-cell-cell (flow-row-cells one)) (list big (cell-in d 0 2)))
  (check-equal? (map flow-cell-cell (flow-row-cells two)) (list big (cell-in d 1 2)) "its part of the second row")
  (check-= (rect-w (flow-cell-bounds (first (flow-row-cells one))))
           (apply + (map (lambda (c) (rect-w (flow-cell-bounds c))) (take (flow-row-cells (fourth (rows f))) 2))) 0.01)
  ;; four paragraphs in two rows: each is found, and all fit
  (define end (flow-place-at f (text-table-cell-to big)))
  (check-eq? (flow-place-row end) two)
  (check-true (<= (+ (flow-place-y end) (flow-row-height (flow-place-line end))) (flow-row-height two))))

(test-case "every place in a table is found again by a click on it"
  (for ([d (list (with-table nine) (with-table nine #:merged '((0 1) (1 2))) (with-table '(("one\ntwo" "\u05E9\u05DC\u05D5\u05DD") ("" "end"))))])
    (define f (table-flow d #:width 240))
    (for ([p (in-range (add1 (rope-length (rich-text-rope d))))] #:when (= p (flow-stop f p 'forward)))
      (define place (flow-place-at f p))
      (define x (+ (flow-place-x place) (flow-caret-x f (flow-place-line place) p)))
      (define hit (flow-place-in f (flow-place-row place) x (+ (flow-place-y place) (/ (flow-row-height (flow-place-line place)) 2))))
      (check-equal? (flow-row-start (flow-place-line hit)) (flow-row-start (flow-place-line place)) (format "the line of ~a" p))
      (define-values (q side) (flow-hit f (flow-place-line hit) (- x (flow-place-x hit))))
      (check-= (+ (flow-place-x hit) (flow-caret-x f (flow-place-line hit) q side)) x 0.6 (format "a click at ~a" p)))))

(test-case "the caret goes from cell to cell and never on a line that ends a row, or into a covered cell"
  (define d (with-table nine #:merged '((0 1) (1 1))))
  (define f (table-flow d))
  (define n (rope-length (rich-text-rope d)))
  (define (steps p dir) (let ([q (flow-step f p dir)]) (if (= q p) '() (cons q (steps q dir)))))
  (define forward (steps 0 'forward))
  (define t (text-table-at d 6))
  (check-equal? (last forward) n)
  (check-equal? (reverse (cons 0 (drop-right forward 1))) (steps n 'back) "the same places back")
  (for ([p (in-list forward)]) (check-equal? (flow-stop f p 'forward) p))
  (check-equal? (walk f 0 'after 'right) forward "and by the arrow")
  (check-not-false (memv (text-table-to t) forward) "out of it"))

(test-case "up and down go to the cell above or below, and out of the table"
  (define d (with-table nine))
  (define f (table-flow d))
  (define (cell-of p) (and (flow-place-cell p) (list (text-table-cell-row (flow-place-cell p)) (text-table-cell-column (flow-place-cell p)))))
  (define x 200)   ; in the middle column
  (define down
    (let loop ([p (flow-place-at f 0)]) (define q (flow-place-beside f p x 'down)) (cons (cell-of p) (if q (loop q) '()))))
  (check-equal? down '(#f (0 1) (1 1) (2 1) #f))
  (define up
    (let loop ([p (flow-place-at f (rope-length (rich-text-rope d)))]) (define q (flow-place-beside f p x 'up)) (cons (cell-of p) (if q (loop q) '()))))
  (check-equal? up (reverse down)))

(test-case "a fold hides a whole table, and of one that has a part of it the table shows"
  (define d (with-table nine))
  (define t (text-table-at d 6))
  (define (folded from to)
    (make-text-flow (rich-text-rope d) #:theme light-theme #:font plain #:ink "black" #:width 400 #:properties (rich-text-properties d)
                    #:sources (list (decoration-set (list (hide-range from to))))))
  (check-equal? (map flow-line? (rows (folded 2 (text-table-to t)))) '(#t))
  (check-equal? (map flow-line? (rows (folded 2 (+ (text-table-from t) 3)))) '(#t #f #f #f #t)))

(define (folded d from to)
  (make-text-flow (rich-text-rope d) #:theme light-theme #:font plain #:ink "black" #:width 400 #:properties (rich-text-properties d)
                  #:sources (list (decoration-set (list (hide-range from to))))))

(test-case "a fold that ends in a table or begins in one leaves the table whole, and hides what is beside it (#498)"
  (define d (with-table nine))
  (define t (text-table-at d 6))
  (define text (rope->string (rich-text-rope d)))
  ;; from the middle of "above" to just before the table: the line break before it stays, so the table starts a row of its own
  (define before (folded d 2 (text-table-from t)))
  (check-equal? (map flow-line? (rows before)) '(#t #f #f #f #t))
  (check-equal? (flow-row-end (first (rows before))) (sub1 (text-table-from t)))
  (check-equal? (flow-step before 2 'forward) (text-table-cell-from (cell-in d 0 0)) "from the fold's start the next place is in the table")
  ;; from inside the table to the middle of "below"
  (define after (folded d (- (text-table-to t) 3) (+ (text-table-to t) 2)))
  (check-equal? (map flow-line? (rows after)) '(#t #f #f #f #t))
  (check-equal? (flow-row-start (last (rows after))) (text-table-to t))
  (check-equal? (flow-hidden-range after (text-table-to t) (add1 (text-table-to t))) (cons (text-table-to t) (+ (text-table-to t) 2)))
  (check-equal? (flow-step after (text-table-to t) 'forward) (+ (text-table-to t) 3) "over what is hidden and the next letter")
  (check-equal? (substring text (text-table-to t)) "below"))

(test-case "a fold inside a cell hides in that cell only, and one over two cells no line of either's row (#498)"
  (define d (with-table '(("one\ntwo\nthree" "b") ("c" "d"))))
  (define cell (cell-in d 0 0))
  (define (lines-of f) (length (filter (lambda (p) (equal? (text-table-cell-from (flow-place-cell p)) (text-table-cell-from cell))) (flow-row-places f (second (rows f))))))
  (define at (text-table-cell-from cell))
  (define f (folded d (+ at 3) (+ at 7)))
  (check-equal? (lines-of f) 2 "the break between one and two is hidden")
  (check-equal? (flow-hidden-range f (+ at 4) (+ at 5)) (cons (+ at 3) (+ at 7)))
  (check-equal? (flow-hidden-range f 0 2) #f)
  (check-true (< (flow-row-height (second (rows f))) (flow-row-height (second (rows (table-flow d))))))
  (define both (folded d (+ at 3) (add1 (text-table-cell-from (cell-in d 0 1)))))
  (check-equal? (map flow-line? (rows both)) '(#t #f #f #t))
  (check-equal? (lines-of both) 1 "one that goes on into another cell hides in this one to its end")
  (check-equal? (length (flow-row-places both (second (rows both)))) 2 "and the other cell keeps its line"))

(test-case "the arrows go through a line of many pieces and back, by every place once (#498)"
  (define f (flow (string-append prose "\nend") #:width 300))
  (define n (string-length prose))
  (define (steps p side dir stop)
    (let loop ([p p] [side side] [out '()])
      (define-values (q s) (flow-move f p side dir))
      (cond [(or (= q stop) (and (= q p) (eq? s side))) (reverse (cons q out))]
            [else (loop q s (if (= q p) out (cons q out)))])))
  (define right (steps 0 'after 'right (add1 n)))
  (check-equal? right (for/list ([i (in-range 1 (+ n 2))]) i) "to the next line")
  (check-equal? (steps n 'before 'left 0) (for/list ([i (in-range (sub1 n) -1 -1)]) i)))

(define (texts-drawn f r)
  (define g (recording-gfx (measure-gfx)))
  (draw-flow-row! g f r 0 0)
  (for/list ([op (in-list (recorded g))] #:when (eq? (vector-ref op 0) 'text)) op))
(test-case "a line's prefix is drawn before its first row and the other before the rest, at the side the line starts on (#498)"
  (for ([s (list latin hebrew)])
    (define bare (flow s #:width 200))
    (define f (flow s #:width 200 (line-decoration 0 #:prefix "\u2022" #:wrap-prefix "> ")))
    (define rs (rows f))
    (check-true (> (length rs) 2))
    (check-equal? (map (lambda (r) (length (texts-drawn f r))) rs) (map (lambda (_) 2) rs) "a prefix and the row's text")
    (check-equal? (length (texts-drawn bare (first (rows bare)))) 1)
    (for ([r (in-list rs)])
      (define-values (left right) (extent f r))
      (define ops (texts-drawn f r))
      (define prefix-x (vector-ref (first ops) 3))
      (if (eq? s latin)
          (check-true (< prefix-x left))
          (check-true (>= prefix-x (- right 1)))))
    (define (glyphs r) (vector-ref (first (texts-drawn f r)) 1))
    (check-false (equal? (glyphs (first rs)) (glyphs (second rs))) "two prefixes")
    (check-equal? (glyphs (second rs)) (glyphs (third rs)))))

;; ---- the space that rows take (#531) -------------------------------------------------------------------

(test-case "an empty line is as high as letters of its break's style would be, and a table's row as its cells (#531)"
  (define (height text . marks) (flow-row-height (flow-row-at (apply flow text marks) 1)))
  (define small (text-style #:size 1/3))
  (define usual (height "a\n\nb"))
  (define letters (flow-row-height (flow-row-at (flow "a\nx\nb" (style-range 2 4 small)) 2)))
  (check-true (< letters usual))
  (check-equal? (flow-row-height (flow-row-at (flow "a\n\nb" (style-range 2 3 small)) 2)) letters)
  (check-true (> (flow-row-height (flow-row-at (flow "a\n\nb" (style-range 2 3 (text-style #:size 2))) 2)) usual))
  (define d (with-table '(("" "b"))))
  (define n (rope-length (rich-text-rope d)))
  (define (row-of . sources)
    (define f (make-text-flow (rich-text-rope d) #:theme light-theme #:font plain #:ink "black" #:width 400 #:properties (rich-text-properties d) #:sources sources))
    (flow-row-height (second (rows f))))
  (check-true (< (row-of (decoration-set (list (style-range 0 n small)))) (row-of))))

(test-case "between two paragraphs is the sum of their spaces, or the larger one where that is asked for (#531)"
  (define (heights larger? after before)
    (define f (make-text-flow (string->rope "one\ntwo\nthree") #:theme light-theme #:font plain #:ink "black" #:larger-space? larger?
                              #:sources (list (decoration-set (list (line-decoration 0 #:space-after after) (line-decoration 4 #:space-before before))))))
    (map flow-row-height (rows f)))
  (define line (third (heights #f 0 0)))
  (check-equal? (heights #f 10 6) (list (+ line 10) (+ line 6) line))
  (check-equal? (heights #t 10 6) (list (+ line 10) line line))
  (check-equal? (heights #t 6 10) (list (+ line 6) (+ line 4) line)))

(test-case "of a text that ends with a table the line behind it can be left out, and then no caret comes there (#583)"
  ;; a text of a table alone: its cells are a, b, c and d
  (define d
    (let*-values ([(d0) (rich-text (string->rope "") empty-property-set)] [(c _sel) (insert-table d0 0 (table-text '(("a" "b") ("c" "d"))))]
                  [(made _back) (change-apply c d0)])
      made))
  (define (made line?)
    (make-text-flow (rich-text-rope d) #:theme light-theme #:font plain #:ink "black" #:width 400 #:properties (rich-text-properties d) #:line-after-table? line?))
  (define n (rope-length (rich-text-rope d)))
  (define-values (with without) (values (made #t) (made #f)))
  (check-equal? (map flow-line? (rows with)) '(#f #f #t))
  (check-equal? (map flow-line? (rows without)) '(#f #f))
  (check-equal? (map flow-row-start (backwards without)) (map flow-row-start (rows without)))
  (define last-cell (text-table-cell-to (text-table-cell-ref (text-table-at d 0) 1 1)))
  (check-equal? (flow-stop with n 'forward) n)
  (for ([dir '(forward back)]) (check-equal? (flow-stop without n dir) last-cell))
  (check-equal? (flow-step with last-cell 'forward) n)
  (check-equal? (flow-step without last-cell 'forward) last-cell)
  (check-equal? (last (walk with 0 'after 'right)) n)
  (check-equal? (last (walk without 0 'after 'right)) last-cell)
  ;; where a table is followed by text nothing is left out
  (define more (with-table nine))
  (check-equal? (length (rows (make-text-flow (rich-text-rope more) #:theme light-theme #:font plain #:ink "black" #:width 400
                                              #:properties (rich-text-properties more) #:line-after-table? #f))) 5))
