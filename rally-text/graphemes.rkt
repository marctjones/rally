#lang racket/base
;; Grapheme clusters of a string: what a person sees as one character. An accented letter written as two code
;; points, a family emoji written as seven, and a carriage return with its line feed are one each. A caret stops
;; only between two of them. The boundaries are Unicode's extended grapheme clusters, as Racket's
;; string-grapheme-span finds them, so every part of an editor that uses these agrees.
;;
;;   (grapheme-floor s pos)   the start of the cluster pos is in, or pos itself on a boundary
;;   (grapheme-next s pos)    the end of the cluster that starts at or holds pos
;;   (grapheme-previous s pos)  the boundary before pos
(require racket/contract/base)
(define (position-in/c s) (integer-in 0 (string-length s)))
(provide
 (contract-out
  [grapheme-floor (->i ([s string?] [pos (s) (position-in/c s)]) [r exact-nonnegative-integer?])]
  [grapheme-next (->i ([s string?] [pos (s) (position-in/c s)]) [r exact-nonnegative-integer?])]
  [grapheme-previous (->i ([s string?] [pos (s) (position-in/c s)]) [r exact-nonnegative-integer?])]))

;; Characters that never join with one of their own kind beside them: ASCII, and the Han and kana letters. Where
;; two meet there is a boundary whatever comes before, so a search may start there and need not read the string
;; from its beginning. A carriage return and its line feed are the exception.
(define (plain? c)
  (or (char<? c #\u80) (char<=? #\u4E00 c #\u9FFF) (char<=? #\u3041 c #\u3096) (char<=? #\u30A1 c #\u30FA)))
(define (sure-boundary? s p)
  (or (= p 0)
      (let ([a (string-ref s (sub1 p))] [b (string-ref s p)])
        (and (plain? a) (plain? b) (not (and (char=? a #\return) (char=? b #\newline)))))))

(define (grapheme-floor s pos)
  (cond
    [(= pos (string-length s)) pos]
    [else
     (define start (let loop ([p pos]) (if (sure-boundary? s p) p (loop (sub1 p)))))
     (let loop ([p start])
       (define next (+ p (string-grapheme-span s p)))
       (if (> next pos) p (loop next)))]))

(define (grapheme-next s pos)
  (cond [(= pos (string-length s)) pos]
        [else (define p (grapheme-floor s pos)) (+ p (string-grapheme-span s p))]))

(define (grapheme-previous s pos)
  (if (= pos 0) 0 (grapheme-floor s (sub1 pos))))
