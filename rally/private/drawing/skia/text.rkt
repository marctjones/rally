#lang racket/base
;; Text shaped by Skia, for drawing/skia/backend.rkt (layer 0): runs as the words the library takes, and what it answers as lines,
;; clusters and the places of carets.
;;
;;   engine                                 the name in the shaped text it can draw
;;   (shape runs width direction indent justify?)   the backend's shape (drawing/drawing-backend.rkt)
;;   caret  hit  range-rects  step                  the backend's too: they take the handle first
;;   (handle-id handle)                     the library's id of shaped text, good while the handle is held
(require "../../base/contract.rkt" racket/list racket/string (only-in racket/math exact-round) (only-in racket/flonum ->fl fl->exact-integer) (only-in ffi/unsafe void/reference-sink) ffi/vector
         "../color.rkt" "../font.rkt" "../shaped-text.rkt" "library.rkt" "kept.rkt" "breaks.rkt"
         (only-in "../../base/geom.rkt" rect rect?) (only-in "../../base/text-lib.rkt" grapheme-floor))
(define position/c exact-nonnegative-integer?)
(define affinity/c (or/c 'before 'after))
(provide engine
         (contract-out
          [shape (-> (listof styled-run?) (or/c #f (>=/c 0)) (or/c 'auto 'ltr 'rtl) real? boolean? (values boolean? (listof layout-line?) any/c))]
          [caret (-> any/c position/c affinity/c rect?)]
          [hit (-> any/c real? real? (values position/c affinity/c))]
          [range-rects (-> any/c position/c position/c (listof rect?))]
          [step (-> any/c position/c affinity/c (or/c 'left 'right) exact-positive-integer? (values position/c affinity/c boolean?))]
          [handle-id (-> any/c exact-positive-integer?)]))
(define engine 'skia)
(define handle-id kept-id)

;; ---- fonts ----------------------------------------------------------------------------------------

;; The families that stand for a kind here. The Mac's interface font has this name for CoreText alone; it is San Francisco,
;; at the optical size and weight asked for, and no family list has it.
(define (kind-names kind)
  (define-values (system monospace serif sans)
    (case (system-type)
      [(macosx) (values ".AppleSystemUIFont" "Menlo" "Times" "Helvetica")]
      [(windows) (values "Segoe UI" "Consolas" "Times New Roman" "Arial")]
      [else (values "system-ui" "monospace" "serif" "sans-serif")]))
  (case kind [(system) system] [(monospace) monospace] [(serif) serif] [else sans]))
;; A font's families, and its features when it asks for some, as the library reads them.
(define names (make-weak-hasheq))     ; by the font itself: to find an equal one takes as long as a tenth of the shaping
(define (font-names font)
  (or (hash-ref names font #f)
      (let* ([features (font-features font)]
             [families (string-join (for/list ([f (in-list (font-families font))]) (if (string? f) f (kind-names f))) ",")]
             [asked (for/list ([tag (in-list (sort (hash-keys features) string<?))]) (format "~a=~a" tag (hash-ref features tag)))]
             [bs (string->bytes/utf-8 (if (null? asked) families (string-append families "\0" (string-join asked ","))))])
        (hash-set! names font bs)
        bs)))

;; ---- shaping --------------------------------------------------------------------------------------

(define underlined 1) (define slanted 2) (define struck 4) (define box 8) (define waved 16)
;; the words of a run, in v from `at` on
(define run-length 11)
(define (put-run! v at r names)
  (define font (styled-run-font r))
  (define-values (size raised) (styled-run-place r))
  (define-values (w ascent descent) (if (box-run? r) (values (box-run-width r) (box-run-ascent r) (box-run-descent r)) (values 0 0 0)))
  (for ([w (in-list (list (string-utf-8-length (styled-run-text r)) size (font-weight font) (bytes-length names)
             (+ (case (styled-run-underline r) [(line) underlined] [(wavy) (+ underlined waved)] [else 0]) (if (styled-run-strike? r) struck 0) (if (eq? (font-slant font) 'normal) 0 slanted) (if (box-run? r) box 0))
             (if (styled-run-ink r) (color-word (styled-run-ink r)) -1)
             w ascent descent raised
             (if (styled-run-underline-ink r) (color-word (styled-run-underline-ink r)) -1)))]
        [i (in-naturals at)])
    (f64vector-set! v i (real->double-flonum w))))

;; Skia counts the glyphs of one run in 16 bits, and one of more than 32,767 ends the process when its clusters are asked for (#504). An
;; unwrapped line of one look is one run, however many it was given as. So a long paragraph goes to the library in pieces, and every other piece is
;; a hundredth of a pixel larger, which keeps Skia from joining them. Texts of up to `most-letters` go as they are.
(define most-letters 15000)          ; a letter may need two glyphs
(define cut-space 500)               ; how far back a cut looks for where a line can end: letters that join or kern are better not parted
(define (short-runs runs)
  (if (<= (for/sum ([r (in-list runs)]) (string-length (styled-run-text r))) most-letters)
      runs
      ;; count: the letters since the last cut
      (let loop ([runs runs] [count 0] [larger? #f])
        (cond
          [(null? runs) '()]
          [else
           (define r (car runs))
           (define n (string-length (styled-run-text r)))
           (define room (- most-letters count))
           (cond
             [(<= n room) (cons (piece r 0 n larger?) (loop (cdr runs) (+ count n) larger?))]
             [else
              (define at (cut-before (styled-run-text r) room))
              (define rest (loop (if (box-run? r) runs (cons (piece r at n #f) (cdr runs))) 0 (not larger?)))
              (if (zero? at) rest (cons (piece r 0 at larger?) rest))])]))))
(define (piece r from to larger?)
  (define font (styled-run-font r))
  (cond [(box-run? r) r]
        [else (run-with-text r (substring (styled-run-text r) from to) (if larger? (font-with font #:size (+ (font-size font) 1/100)) font))]))
;; Where to cut text at `most` or before it: where a line could end, or else between two graphemes. 0 when the text is better left to the next piece.
(define (cut-before text most)
  (define from (max 0 (- most cut-space)))
  ;; a little of what comes after the cut is looked at too: whether a line can end somewhere turns on both sides
  (define breaks (or (text-breaks 'line (substring text from (min (string-length text) (+ most 50)))) (vector)))
  (or (for/last ([b (in-vector breaks)] #:when (let ([i (+ from b)]) (and (< from i) (<= i most) (= i (grapheme-floor text i))))) (+ from b))
      (let ([at (grapheme-floor text most)])
        ;; a pile of accents longer than a piece is cut all the same
        (if (and (zero? at) (= most most-letters)) most at))))
(module+ cutting (provide cut-before))      ; for rally-tests/rally-text-words-test.rkt

(define line-words 7) (define cluster-words 6)
(define room (+ 2 (* 10 line-words)))
(define (shape given width direction indent justify?)
  (define runs (short-runs given))
  (define names (map (lambda (r) (font-names (styled-run-font r))) runs))
  (define words-of-runs (make-f64vector (* run-length (length runs))))
  (for ([r (in-list runs)] [n (in-list names)] [i (in-naturals)]) (put-run! words-of-runs (* i run-length) r n))
  (define out (make-f64vector room))
  (define id
    (rs-shape (string->bytes/utf-8 (apply string-append (map styled-run-text runs)))
              words-of-runs (length runs) (apply bytes-append names)
              (if width (real->double-flonum width) -1.0) (real->double-flonum indent) (case direction [(ltr) 0] [(rtl) 1] [else -1]) justify? out))
  (define handle (keep id))
  (define (whole v i) (inexact->exact (f64vector-ref v i)))
  (define n (whole out 0))
  (define words (+ 2 (* line-words n)))
  (define all (if (<= words room) out (let ([v (make-f64vector words)]) (rs-lines id v) v)))
  (define clusters (held-weakly (lambda () (read-clusters handle n))))
  (values (= 1.0 (f64vector-ref all 1))
          (for/list ([i (in-range n)])
            (define at (+ 2 (* line-words i)))
            (define (size k) (max 0.0 (f64vector-ref all (+ at k))))
            (make-layout-line (whole all at) (whole all (+ at 1)) (f64vector-ref all (+ at 2)) (f64vector-ref all (+ at 3))
                              (size 4) (size 5) (f64vector-ref all (+ at 6)) (lambda () (vector-ref (clusters) i))))
          handle))

;; For each of n lines, a vector of its clusters in the order they are drawn, cut by the characters a reader sees.
(define (read-clusters handle n)
  (define id (kept-id handle))
  (define v (make-f64vector (max 1 (rs-stops id (make-f64vector 0)))))
  (define words (rs-stops id v))
  (void/reference-sink handle)
  (define lines (make-vector n '()))
  (for ([i (in-range (- words cluster-words) -1 (- cluster-words))])
    (define (at k) (f64vector-ref v (+ i k)))
    (define (whole k) (inexact->exact (at k)))
    (define c (cluster (whole 1) (whole 2) (at 3) (max 0.0 (at 4)) (= 1.0 (at 5))))
    (vector-set! lines (whole 0) (cons c (vector-ref lines (whole 0)))))
  (for/vector #:length n ([cs (in-vector lines)]) (list->vector cs)))

;; ---- the caret ------------------------------------------------------------------------------------

;; Each asks the library, which works the places out at the first question about a paragraph and keeps them. A vector for its answer
;; is made at each call, for another thread may ask in between. The handle is held until the library has answered.
(define (unanswered) (error 'skia "where a caret is could not be told: ~a" (rs-problem)))
(define (bit affinity) (if (eq? affinity 'after) 1 0))
(define (position-in out) (fl->exact-integer (f64vector-ref out 0)))
(define (affinity-in out) (if (= 1.0 (f64vector-ref out 1)) 'after 'before))

(define (caret handle pos affinity)
  (define out (make-f64vector 5))
  (when (eqv? 0 (rs-caret (kept-id handle) pos (bit affinity) out)) (unanswered))
  (void/reference-sink handle)
  (rect (f64vector-ref out 0) (f64vector-ref out 1) 0 (f64vector-ref out 2)))

(define (hit handle x y)
  (define out (make-f64vector 2))
  (when (eqv? 0 (rs-hit (kept-id handle) (real->double-flonum x) (real->double-flonum y) out)) (unanswered))
  (void/reference-sink handle)
  (values (position-in out) (affinity-in out)))

(define rect-words 4)
(define most-range-words (* 4 rect-words))     ; a range is seldom more than a few rectangles; one that is more is asked for again
(define (range-rects handle from to)
  (define id (kept-id handle))
  (define few (make-f64vector most-range-words))
  (define words (rs-range-rects id from to few))
  (define out (if (<= words most-range-words) few (let ([v (make-f64vector words)]) (rs-range-rects id from to v) v)))
  (void/reference-sink handle)
  (when (negative? words) (unanswered))
  (for/list ([i (in-range 0 words rect-words)])
    (rect (f64vector-ref out i) (f64vector-ref out (+ i 1)) (f64vector-ref out (+ i 2)) (f64vector-ref out (+ i 3)))))

(define (step handle pos affinity direction n)
  (define out (make-f64vector 2))
  (define told (rs-step (kept-id handle) pos (bit affinity) (if (eq? direction 'right) 1 0) n out))
  (void/reference-sink handle)
  (when (negative? told) (unanswered))
  (values (position-in out) (affinity-in out) (eqv? told 1)))
