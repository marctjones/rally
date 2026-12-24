#lang racket/base
;; A text as macOS's accessibility clients ask about it (layer 3, rally #180): by UTF-16 unit and by line number, where
;; Rally counts characters and lays out only the rows in view. Pure, so it is tested on every OS.
;;
;;   (make-ax-text string runs)   runs: the text-runs of semantics.rkt, the rows in view
;;   (ax-text-string t)           the text; a NUL, which would end a C string, is a space in it
;;   (char->unit t i)  (unit->char t u)     a position in one count as in the other. One inside a pair is the pair's
;;                                          start, and one past the end is the end
;;   (line-at t i)                the number of the line that holds the character at i
;;   (line-range t k)             where line k starts and the next one does (two values), or #f #f when there is none
;;   (cluster-range t i)          the ends of the character, as a person counts, that holds i
;;
;; A line is a row where the rows are known, and a line of the text elsewhere. A row that shows several lines of the
;; text, over a fold, is one. So numbers change as the view scrolls; a client asks for a number and uses it at once.
(require racket/contract/base "../../tree/semantics.rkt")
(define index/c exact-nonnegative-integer?)
(provide
 (contract-out
  [make-ax-text (-> string? (listof text-run?) ax-text?)]
  [ax-text? (-> any/c boolean?)]
  [ax-text-string (-> ax-text? string?)]
  [char->unit (-> ax-text? index/c index/c)]
  [unit->char (-> ax-text? index/c index/c)]
  [line-at (-> ax-text? index/c index/c)]
  [line-range (-> ax-text? index/c (values (or/c #f index/c) (or/c #f index/c)))]
  [cluster-range (-> ax-text? index/c (values index/c index/c))]))

;; wide: where the characters of two units are; starts: where the lines start. Both in order.
(struct ax-text (string wide starts))

(define (make-ax-text s0 runs)
  (define s (if (for/or ([c (in-string s0)]) (char=? c #\nul)) (string-map* s0) s0))
  (define n (string-length s))
  (define rows (sort (for/list ([r (in-list runs)] #:when (<= (text-run-start r) n))
                       (cons (text-run-start r) (+ (text-run-start r) (string-length (text-run-text r)))))
                     < #:key car))
  (define wide (for/vector ([c (in-string s)] [i (in-naturals)] #:when (> (char->integer c) #xFFFF)) i))
  ;; the text's own lines, but for those that start inside a row, and the rows
  (define own (cons 0 (for/list ([c (in-string s)] [i (in-naturals 1)] #:when (char=? c #\newline)) i)))
  (define starts
    (let loop ([own own] [rows rows] [out '()])
      (cond
        [(null? rows) (append (reverse out) own)]
        [(and (pair? own) (< (car own) (caar rows))) (loop (cdr own) rows (cons (car own) out))]
        [else
         (define-values (a b) (values (caar rows) (cdar rows)))
         (loop (let skip ([own own]) (if (and (pair? own) (or (= (car own) a) (< a (car own) b))) (skip (cdr own)) own))
               (cdr rows)
               (if (and (pair? out) (= (car out) a)) out (cons a out)))])))
  (ax-text s wide (list->vector starts)))
(define (string-map* s) (build-string (string-length s) (lambda (i) (let ([c (string-ref s i)]) (if (char=? c #\nul) #\space c)))))

;; How many of v's numbers, which go up, are ok; ok holds for the first ones and for none after.
(define (count-while v ok)
  (let loop ([lo 0] [hi (vector-length v)])
    (if (= lo hi) lo
        (let ([mid (quotient (+ lo hi) 2)]) (if (ok (vector-ref v mid) mid) (loop (add1 mid) hi) (loop lo mid))))))

(define (size t) (string-length (ax-text-string t)))
(define (char->unit t i0)
  (define i (min i0 (size t)))
  (+ i (count-while (ax-text-wide t) (lambda (w _k) (< w i)))))
(define (unit->char t u)
  ;; the wide character at w, the kth, takes the units w+k and w+k+1
  (define k (count-while (ax-text-wide t) (lambda (w k) (<= (+ w k 2) u))))
  (define i (- u k))
  (min (size t)
       (if (and (< k (vector-length (ax-text-wide t))) (< (vector-ref (ax-text-wide t) k) i)) (sub1 i) i)))

(define (line-at t i) (max 0 (sub1 (count-while (ax-text-starts t) (lambda (s _k) (<= s i))))))
(define (line-range t k)
  (define starts (ax-text-starts t))
  (if (< k (vector-length starts))
      (values (vector-ref starts k) (if (< (add1 k) (vector-length starts)) (vector-ref starts (add1 k)) (size t)))
      (values #f #f)))

(define (cluster-range t i)
  (define s (ax-text-string t)) (define n (size t))
  (define-values (from _to) (line-range t (line-at t i)))
  (if (>= i n)
      (values n n)
      (let loop ([a from])
        (define b (+ a (max 1 (string-grapheme-span s a n))))
        (if (< i b) (values a b) (loop b)))))
