#lang racket/base
;; Where a caret can stand (text-layout-caret, -hit, -selection, -move and -step, and a line's clusters, drawing/text-layout.rkt), as the Skia library
;; answers it (native/rally-skia/src/stops.rs), against the same rules in Racket, which are written down here and nowhere else: for paragraphs drawn
;; by lot, every position and both affinities. The two must say the same, to a hair. It also prints how long one caret takes each way in a
;; fresh paragraph of 1,000 letters. And no way of editing reads a line's clusters: a backend that counts them says so.
(require rackunit racket/list racket/string ffi/vector "../rally/private/base/geom.rkt" "../rally/private/drawing/font.rkt"
         "../rally/private/drawing/text-layout.rkt" (submod "../rally/private/drawing/text-layout.rkt" shaped) "../rally/private/drawing/shaped-text.rkt"
         "../rally/private/drawing/drawing-backend.rkt" "../rally/private/drawing/current-backend.rkt"
         "../rally/private/drawing/skia/library.rkt" "../rally/private/drawing/skia/kept.rkt"
         "../rally/private/base/text-lib.rkt" "../rally/private/mechanisms/input.rkt" "../rally/private/mechanisms/text-view-state.rkt" "../rally/private/elements/text-view.rkt"
         "../rally/private/elements/text-field.rkt" "../rally/private/runtime/root.rkt" "../rally/private/host/headless.rkt" "../rally/private/theme/default.rkt")

;; ---- the rules --------------------------------------------------------------------------------------

;; A layout as the rules go by it: its lines, each with the clusters that the shaper drew, cut by the rules.
(struct ruled (layout lines))
(struct ruled-line (line clusters in-order?))
(define (at-line of ln) (of (ruled-line-line ln)))
(define (rule l)
  (define id (kept-id (shaped-text-handle (text-layout-shaped l))))
  (define words (make-f64vector (max 1 (rs-clusters id (make-f64vector 0)))))
  (define raw (for/list ([i (in-range 0 (rs-clusters id words) 6)])
                (define (word k) (f64vector-ref words (+ i k)))
                (define (whole k) (inexact->exact (word k)))
                (cons (whole 0) (cluster (whole 1) (whole 2) (word 3) (max 0.0 (word 4)) (= 1.0 (word 5))))))
  (ruled l (for/list ([ln (in-list (text-layout-lines l))] [i (in-naturals)])
             (define cs (by-grapheme (text-layout-text l) (ruled-line ln #f #f) (for/list ([c (in-list raw)] #:when (= (car c) i)) (cdr c))))
             (ruled-line ln cs (for/and ([i (in-range 1 (vector-length cs))]) (<= (cluster-to (vector-ref cs (sub1 i))) (cluster-from (vector-ref cs i))))))))

;; A shaper's clusters follow the font: a ligature (ffi) is one cluster of three characters, and an accent the font
;; has no joined glyph for is a cluster of its own. The caret follows the reader, so a ligature is shared out among
;; its characters and an accent joins its letter.
(define (by-grapheme text ln raw-clusters)
  (define raw (join-empty text (sort raw-clusters < #:key cluster-from)))
  (define end (at-line layout-line-to ln))
  (define (starts-in from to)
    (let loop ([p (let ([f (grapheme-floor text from)]) (if (< f from) (grapheme-next text from) f))])
      (if (< p to) (cons p (loop (grapheme-next text p))) '())))
  ;; no character below U+0300 joins the one before it, but for a line feed, which a paragraph has none of
  (define (apart? p) (or (= p (string-length text)) (char<? (string-ref text p) #\u0300)))
  ;; c shared out among the characters that start in it, or joined to the last one when none does
  (define (share-out c starts out)
    (define k (length starts))
    (define x (cluster-x c)) (define w (cluster-w c)) (define rtl? (cluster-rtl? c))
    (cond
      [(pair? starts)
       (define share (/ w k))
       (for/fold ([out out]) ([p (in-list starts)] [i (in-naturals)])
         (cons (cluster p (min end (grapheme-next text p)) (+ x (* share (if rtl? (- k 1 i) i))) share rtl?) out))]
      [(pair? out)
       (define before (car out))
       (define left (min x (cluster-x before)))
       (define right (max (+ x w) (+ (cluster-x before) (cluster-w before))))
       ;; A joiner before a tab takes the paragraph's direction, so it may be drawn far from its letter, with other
       ;; text between them; the letter keeps its own place then.
       (if (<= (- right left) (+ w (cluster-w before) 0.01))
           (cons (struct-copy cluster before [x left] [w (- right left)]) (cdr out))
           out)]
      [else (list (struct-copy cluster c [to (max (cluster-to c) (min end (grapheme-next text (cluster-from c))))]))]))
  (define pieces
    (for/fold ([out '()]) ([c (in-list raw)])
      (if (and (= (cluster-to c) (add1 (cluster-from c))) (apart? (cluster-from c)) (apart? (cluster-to c)))
          (cons c out)
          (share-out c (starts-in (cluster-from c) (cluster-to c)) out))))
  (list->vector (sort (reverse pieces) drawn-before?)))

;; Is a drawn to the left of b? A cluster of no width, such as the space a wrapped line ends in, starts where the
;; next one does and is left of it; two of them are in their direction's order.
(define (drawn-before? a b)
  (define xa (cluster-x a)) (define xb (cluster-x b))
  (define empty-a? (zero? (cluster-w a))) (define empty-b? (zero? (cluster-w b)))
  (cond [(not (= xa xb)) (< xa xb)]
        [(not (eq? empty-a? empty-b?)) empty-a?]
        [else (if (cluster-rtl? a) (> (cluster-from a) (cluster-from b)) (< (cluster-from a) (cluster-from b)))]))

;; Some fonts draw a joined pair (Arabic lam and alef) as one glyph and give the second letter a cluster of no width.
;; The two are one cluster then, shared out as a ligature is, or two caret stops would be in one place.
(define (join-empty text cs)
  (for/fold ([out '()] #:result (reverse out)) ([c (in-list cs)])
    (if (and (pair? out) (zero? (cluster-w c)) (eq? (cluster-rtl? c) (cluster-rtl? (car out)))
             (char-alphabetic? (string-ref text (cluster-from c))))
        (cons (struct-copy cluster (car out) [to (cluster-to c)]) (cdr out))
        (cons c out))))

;; The line a position is on, as (values line index).
(define (line-of l pos affinity)
  (define lines (ruled-lines l))
  (define i (or (for/last ([ln (in-list lines)] [i (in-naturals)]
                           #:when (if (eq? affinity 'after) (<= (at-line layout-line-from ln) pos) (or (= i 0) (< (at-line layout-line-from ln) pos))))
                  i)
                0))
  (values (list-ref lines i) i))

;; Where the caret stands for a position, as (values position line index): not inside a character, but for one that a
;; line starts or ends in (a line may wrap between a space and an accent), which that line's edge is a place in.
(define (stop-at l pos affinity)
  (define-values (ln i) (line-of l pos affinity))
  (values (if (or (= pos (at-line layout-line-from ln)) (= pos (at-line layout-line-to ln)))
              pos
              (max (at-line layout-line-from ln) (grapheme-floor (text-layout-text (ruled-layout l)) pos)))
          ln i))

;; The place of a position on its line: how many clusters are drawn to its left.
(define (place-on ln pos affinity)
  (define cs (ruled-line-clusters ln))
  (define (find-by accessor) (for/first ([c (in-vector cs)] [i (in-naturals)] #:when (= (accessor c) pos)) i))
  (define (at-start) (let ([i (find-by cluster-from)]) (and i (if (cluster-rtl? (vector-ref cs i)) (add1 i) i))))
  (define (at-end) (let ([i (find-by cluster-to)]) (and i (if (cluster-rtl? (vector-ref cs i)) i (add1 i)))))
  (or (if (eq? affinity 'after) (or (at-start) (at-end)) (or (at-end) (at-start))) 0))

(define (place-x ln place)
  (define cs (ruled-line-clusters ln))
  (define n (vector-length cs))
  (cond [(= n 0) (at-line layout-line-x ln)]
        [(< place n) (cluster-x (vector-ref cs place))]
        [else (define c (vector-ref cs (sub1 n))) (+ (cluster-x c) (cluster-w c))]))

(define (rule-caret l pos [affinity 'after])
  (define-values (p ln _i) (stop-at l pos affinity))
  (rect (place-x ln (place-on ln p affinity)) (at-line layout-line-top ln) 0 (at-line layout-line-height ln)))

;; The position at one side of a cluster, held to that cluster.
(define (side-of c side)
  (if (eq? (cluster-rtl? c) (eq? side 'left))
      (values (cluster-to c) 'before)
      (values (cluster-from c) 'after)))

(define (rule-hit l x y)
  (define lines (ruled-lines l))
  (define ln (or (for/first ([ln (in-list lines)] #:when (< y (+ (at-line layout-line-top ln) (at-line layout-line-height ln)))) ln) (last lines)))
  (define cs (ruled-line-clusters ln))
  (define n (vector-length cs))
  (cond
    [(= n 0) (values (at-line layout-line-from ln) 'after)]
    [else
     (define i (or (for/first ([c (in-vector cs)] [i (in-naturals)] #:when (< x (+ (cluster-x c) (cluster-w c)))) i) (sub1 n)))
     (define c (vector-ref cs i))
     (define side (if (< x (+ (cluster-x c) (/ (cluster-w c) 2))) 'left 'right))
     ;; Letters of two runs may overlap by a little, with a joiner of no width in between. A caret's place that is nearer than the
     ;; letter's own side is the one meant then (rally #662); in all other lines there is none
     (define (away place) (abs (- x (place-x ln place))))
     (define nearer
       (for/fold ([best (if (eq? side 'left) i (add1 i))]) ([place (in-range n)]) (if (< (away place) (- (away best) 0.01)) place best)))
     (cond [(= nearer (if (eq? side 'left) i (add1 i))) (side-of c side)]
           [else (side-of (vector-ref cs nearer) 'left)])]))

;; The line's clusters, from the left, but for those at its start that end at from or before. In a line whose clusters
;; are in the text's order they are found by halving: a row with many styles asks once for each.
(define (clusters-from ln from)
  (define cs (ruled-line-clusters ln))
  (in-vector cs (if (ruled-line-in-order? ln)
                    (let loop ([low 0] [high (vector-length cs)])
                      (define middle (quotient (+ low high) 2))
                      (cond [(= low high) low]
                            [(> (cluster-to (vector-ref cs middle)) from) (loop low middle)]
                            [else (loop (add1 middle) high)]))
                    0)))
(define (rule-selection l from0 to0)
  (define from (min from0 to0)) (define to (max from0 to0))
  (append*
   (for/list ([ln (in-list (ruled-lines l))])
     (define spans   ; from left to right, neighbours joined, the last one first
       (for/fold ([out '()]) ([c (clusters-from ln from)]
                              #:break (and (ruled-line-in-order? ln) (>= (cluster-from c) to))
                              #:when (and (< (cluster-from c) to) (> (cluster-to c) from)))
         (define a (cluster-x c)) (define b (+ a (cluster-w c)))
         (if (and (pair? out) (<= (- a (cdar out)) 0.01))
             (cons (cons (caar out) b) (cdr out))
             (cons (cons a b) out))))
     (for/list ([s (in-list (reverse spans))])
       (rect (car s) (at-line layout-line-top ln) (- (cdr s) (car s)) (at-line layout-line-height ln))))))

;; The first of the steps that way whose place is good, or where it was when none is. The steps are counted by what is
;; drawn, not from place to place, so they end: two drawn places may be one position.
(define (rule-step l pos affinity direction good?)
  (define lines (ruled-lines l))
  (define-values (p ln i) (stop-at l pos affinity))
  (define right? (eq? direction 'right))
  (define line-step (if (eq? right? (text-layout-rtl? (ruled-layout l))) -1 1))
  (define (first-place ln) (if right? 0 (vector-length (ruled-line-clusters ln))))
  ;; Going on at the end of a wrapped line, the caret is drawn at the start of the next one, the same position. Only
  ;; when that is the next line's edge: a line that starts with a run of the other direction starts inside itself.
  (define (place-of c)
    (define-values (q side) (side-of c direction))
    (define after-line (and (eq? side 'before) (= line-step 1)
                            (for/first ([o (in-list (cdr lines))] #:when (= (at-line layout-line-from o) q)) o)))
    (values q (if (and after-line (= (place-on after-line q 'after) (first-place after-line))) 'after side)))
  (let loop ([ln ln] [i i] [place (place-on ln p affinity)])
    (define cs (ruled-line-clusters ln))
    (define k (if right? place (sub1 place)))
    (define next-i (+ i line-step))
    (cond
      [(and (<= 0 k) (< k (vector-length cs)))
       (define-values (q side) (place-of (vector-ref cs k)))
       (if (good? q side) (values q side) (loop ln i (if right? (add1 k) k)))]
      [(and (<= 0 next-i) (< next-i (length lines)))
       (define next (list-ref lines next-i))
       (loop next next-i (first-place next))]
      [else (values p affinity)])))

;; ---- paragraphs drawn by lot, and the two compared --------------------------------------------------

(define pieces
  '#("office " "waffle " "fi" "abc " "x" " " "  " "e\u0301" "\u00E9t\u00E9 " "a\u0301\u0302b" "\u05E9\u05DC\u05D5\u05DD " "\u05D0\u05D1 " "\u0633\u0644\u0627\u0645 " "\u0644\u0627"
     "\u0627\u0644\u0639\u0631\u0628\u064A\u0629 " "\t" "\U0001F468\u200D\U0001F469\u200D\U0001F467" "\U0001F1EB\U0001F1F7" "\U0001F600" "\u0E2A\u0E27\u0E31\u0E2A\u0E14\u0E35 "
     "\u0915\u094D\u0937\u093F " "\u65E5\u672C\u8A9E" "a\u200Db" "\u200D" "co\u00ADoperate " "12.5 " "(\u05D0) " "\uD55C\u1100\u1161 " "\u0E01\u0E33 " "\u0301" "1\u20E3"))
(define fonts (list (font #:size 14 #:family 'sans-serif) (font #:size 20 #:family 'serif #:weight 'bold) (font #:size 11 #:family 'monospace)))
(define (some-runs)
  (for/list ([_ (in-range (add1 (random 3)))])
    (if (zero? (random 12))
        (make-box-run (first fonts) "black" (+ 5 (random 30)) 10 3)
        (styled-run (string-append* (for/list ([_ (in-range (add1 (random 9)))]) (vector-ref pieces (random (vector-length pieces)))))
                    (list-ref fonts (random 3)) (if (zero? (random 3)) "red" "black")))))
(define (some-layout)
  (lay-out-text (some-runs) #:width (and (zero? (random 2)) (+ 30 (random 200))) #:direction (list-ref '(auto ltr rtl) (random 3))
                #:indent (if (zero? (random 4)) (- (random 40) 20) 0) #:justify? (zero? (random 4))))
(define (near? a b) (< (abs (- a b)) 1e-6))
(define (near-rect? a b) (for/and ([of (list rect-x rect-y rect-w rect-h)]) (near? (of a) (of b))))
(define-syntax-rule (values-of e) (call-with-values (lambda () e) list))

(define (compare l)
  (define r (rule l)) (define text (text-layout-text l)) (define n (string-length text))
  (define lines (text-layout-lines l))
  (define (told what . more) (format "~a ~s in ~s, lines ~s" what more text (map (lambda (ln) (list (layout-line-from ln) (layout-line-to ln))) lines)))
  (for ([ln (in-list lines)] [ruled (in-list (ruled-lines r))])
    (define theirs (layout-line-clusters ln)) (define ours (ruled-line-clusters ruled))
    (check-true (and (= (vector-length theirs) (vector-length ours))
                     (for/and ([a (in-vector theirs)] [b (in-vector ours)])
                       (and (= (cluster-from a) (cluster-from b)) (= (cluster-to a) (cluster-to b)) (eq? (cluster-rtl? a) (cluster-rtl? b))
                            (near? (cluster-x a) (cluster-x b)) (near? (cluster-w a) (cluster-w b)))))
                (told "clusters" theirs ours)))
  (for* ([pos (in-range (add1 n))] [affinity '(before after)])
    (define-values (theirs ours) (values (text-layout-caret l pos affinity) (rule-caret r pos affinity)))
    (check-true (near-rect? theirs ours) (told "caret" pos affinity theirs ours))
    (for ([dir '(left right)])
      (check-equal? (values-of (text-layout-move l pos affinity dir)) (values-of (rule-step r pos affinity dir (lambda (q side) #t))) (told "move" pos affinity dir))
      ;; the third step that way, for a caller that takes only some places; and what each was asked about on the way
      (define (third step l)
        (define asked '())
        (define to (values-of (step l pos affinity dir (lambda (q side) (set! asked (cons (cons q side) asked)) (= (length asked) 3)))))
        (cons to asked))
      (check-equal? (third text-layout-step l) (third rule-step r) (told "third step" pos affinity dir))))
  (for ([_ (in-range 12)])
    (define from (random (add1 n))) (define to (random (add1 n)))
    (define-values (theirs ours) (values (text-layout-selection l from to) (rule-selection r from to)))
    (check-true (and (= (length theirs) (length ours)) (andmap near-rect? theirs ours)) (told "range" from to theirs ours)))
  (for* ([x (in-range -5.0 (+ (text-layout-width l) 12) 3.7)] [y (in-range -3.0 (+ (text-layout-height l) 8) 6.1)])
    (check-equal? (values-of (text-layout-hit l x y)) (values-of (rule-hit r x y)) (told "hit" x y))))

(test-case "the library and Racket place carets, hits, ranges and steps alike"
  (random-seed 20261231)
  (for ([_ (in-range 400)]) (compare (some-layout)))
  (for ([s '("" "a" "\u05D0" "ab\tcd" "\u200D\tx" "ffi" "\u0644\u0627")])
    (compare (lay-out-text (list (styled-run s (first fonts) "black"))))
    (compare (lay-out-text (list (styled-run s (first fonts) "black")) #:width 12))))
(test-case "a label, which the library shapes without a paragraph, is placed as its paragraph is"
  (random-seed 3)
  (define letters "AVTofficeWaffle fi fl ff. yTo,r-12 ij_Ly")
  (for ([_ (in-range 300)])
    (define s (list->string (for/list ([_ (in-range (add1 (random 30)))]) (string-ref letters (random (string-length letters))))))
    (compare (lay-out-text (list (styled-run s (list-ref fonts (random 3)) "black"))))))
(test-case "the characters a reader sees are ICU's and rally-text's alike"
  (random-seed 7)
  (for ([_ (in-range 400)])
    (define s (string-append* (for/list ([_ (in-range (random 12))]) (vector-ref pieces (random (vector-length pieces))))))
    (define v (make-u32vector (+ 2 (string-length s))))
    (define n (rs-breaks 3 (string->bytes/utf-8 s) #"" v))
    (check-equal? (for/list ([i n]) (u32vector-ref v i))
                  (let loop ([p 0]) (if (>= p (string-length s)) (list (string-length s)) (cons p (loop (grapheme-next s p)))))
                  s)))

;; ---- what one caret takes ---------------------------------------------------------------------------

;; In a fresh paragraph of 1,000 letters: the clusters read and cut in Racket, against the library asked.
(define (timed width ask)
  (define ls (for/list ([i 200]) (lay-out-text (list (styled-run (string-append (make-string 999 #\a) (number->string (modulo i 10))) (first fonts) "black")) #:width width)))
  (collect-garbage)
  (define-values (t0 m0) (values (current-inexact-milliseconds) (current-memory-use 'cumulative)))
  (for ([l ls]) (ask l))
  (values (/ (- (current-inexact-milliseconds) t0) 200) (quotient (- (current-memory-use 'cumulative) m0) 200)))
(for ([what '("label" "paragraph")] [width '(#f 100000)])
  (define-values (old-ms old-bytes) (timed width (lambda (l) (rule-caret (rule l) 500 'after))))
  (define-values (new-ms new-bytes) (timed width (lambda (l) (text-layout-caret l 500 'after))))
  (define (to-3 x) (/ (round (* 1000 x)) 1000.0))
  (printf "one caret in a fresh ~a of 1,000 letters: the rules in Racket ~a ms and ~a bytes, the library ~a ms and ~a bytes\n"
          what (to-3 old-ms) old-bytes (to-3 new-ms) new-bytes))

;; ---- editing reads no clusters ----------------------------------------------------------------------

(test-case "typing, the arrow keys, a click, a selection and tab stops read no line's clusters"
  (define reads 0)
  (define skia (current-drawing-backend))
  (define counting
    (struct-copy drawing-backend skia
      [shape (lambda (runs width direction indent justify?)
               (define-values (rtl? lines handle) ((drawing-backend-shape skia) runs width direction indent justify?))
               (values rtl?
                       (for/list ([ln (in-list lines)])
                         (make-layout-line (layout-line-from ln) (layout-line-to ln) (layout-line-x ln) (layout-line-top ln) (layout-line-width ln) (layout-line-height ln)
                                           (layout-line-baseline ln) (lambda () (set! reads (add1 reads)) (layout-line-clusters ln))))
                       handle))]))
  (define (edit! el)
    (define hl (make-headless el #:width 300 #:height 200 #:theme light-theme))
    (root-focus! (headless-root hl) el)
    (headless-frame! hl)
    (define (key! k . mods) (headless-key! hl k #:mods mods) (headless-frame! hl))
    (for ([c (in-string "office \u05E9\u05DC\u05D5\u05DD e\u0301 now")]) (key! c))
    (for ([k '(left left right home end up down backspace delete)]) (key! k))
    (for ([k '(left left right home end up down)]) (key! k 'shift))
    (headless-click! hl 40 12) (headless-frame! hl)
    (key! #\a (shortcut-mod)))
  (parameterize ([current-drawing-backend counting])
    (edit! (text-field ""))
    (edit! (text-view (text-document (string-append* (for/list ([i 30]) (format "line ~a of a text that wraps at the width of its view, \u05E9\u05DC\u05D5\u05DD\n" i))))))
    (check-equal? reads 0)
    ;; and it does count
    (define l (lay-out-text (list (styled-run "ab" (first fonts) "black"))))
    (check-equal? (vector-length (layout-line-clusters (car (text-layout-lines l)))) 2)
    (check-equal? reads 1)))
