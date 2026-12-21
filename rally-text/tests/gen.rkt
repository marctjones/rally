#lang racket/base
;; Seeded generators and a property runner for the rally-text tests: each failure names the seed, the run
;; and the step that reproduce it. Its own, not rackcheck: this package depends on `base` only.
(require rackunit racket/string racket/list)
(provide run-property random-text-string random-edit random-pos random-side oracle-replace
         string-lines line-start line-end
         random-specs apply-specs id-map)

;; (body rng run) runs once per run with its own generator; a raised exception or a failing check
;; inside is reported with the seed and the run. The default bounds keep the suite fast.
(define (run-property name body #:seed [seed 1] #:runs [runs 200])
  (for ([run (in-range runs)])
    (define rng (make-pseudo-random-generator))
    (parameterize ([current-pseudo-random-generator rng]) (random-seed (+ (* seed 100003) run)))
    (with-handlers ([exn:fail? (lambda (e)
                                 (fail (format "~a: seed ~a, run ~a: ~a" name seed run (describe e))))])
      (body rng run))))

;; A failed check's message is often empty; its stack holds the actual and expected values.
(define (describe e)
  (if (exn:test:check? e)
      (string-join (for/list ([i (in-list (exn:test:check-stack e))]
                              #:when (memq (check-info-name i) '(actual expected message)))
                     (format "~a: ~e" (check-info-name i) (check-info-value i)))
                   "; ")
      (exn-message e)))

;; Characters chosen to reach every chunk edge case: one-, two-, three- and four-byte UTF-8, "\n",
;; "\r", and "\r\n" pairs.
(define alphabet (vector "a" "b" "z" " " "\n" "\n" "\r\n" "\r" "é" "ü" "€" "中" "😀" "𝄞"))

(define (random-text-string rng [max-len 60])
  (string-append* (for/list ([_ (in-range (random (add1 max-len) rng))])
                    (vector-ref alphabet (random (vector-length alphabet) rng)))))

(define (random-pos rng len) (random (add1 len) rng))
(define (random-side rng) (if (zero? (random 2 rng)) 'before 'after))

;; A random edit of a string of length len: (list from to inserted), with empty edits, edits at
;; the ends and pure insertions and deletions all likely.
(define (random-edit rng len)
  (define from (case (random 6 rng) [(0) 0] [(1) len] [else (random-pos rng len)]))
  (define to (case (random 4 rng) [(0) from] [else (+ from (random (add1 (- len from)) rng))]))
  (define ins (case (random 3 rng) [(0) ""] [else (random-text-string rng 12)]))
  (list from to ins))

(define (oracle-replace s from to ins) (string-append (substring s 0 from) ins (substring s to)))

;; The oracle's lines, by the engine's rule: only "\n" breaks a line; a line's end is before its
;; "\n" or "\r\n".
(define (string-lines s) (if (string=? s "") (list "") (string-split s "\n" #:trim? #f)))
(define (line-start s line)
  (let loop ([i 0] [l 1]) (if (= l line) i (loop (add1 (for/first ([k (in-range i (string-length s))] #:when (char=? (string-ref s k) #\newline)) k)) (add1 l)))))
(define (line-end s line)
  (define st (line-start s line))
  (define nl (for/first ([k (in-range st (string-length s))] #:when (char=? (string-ref s k) #\newline)) k))
  (cond [(not nl) (string-length s)]
        [(and (> nl st) (char=? (string-ref s (sub1 nl)) #\return)) (sub1 nl)]
        [else nl]))

;; Random replacements of a document of length len, in order. Unless touching? is true, two never
;; touch (a kept character between each), so each is one replacement of the canonical form.
(define (random-specs rng len #:touching? [touching? #f])
  (let loop ([at 0] [acc '()])
    (define skip (if (> at len) 0 (random (add1 (min 6 (- len at))) rng)))
    (define from (+ at (if (and (not touching?) (pair? acc)) (max 1 skip) skip)))
    (cond
      [(or (> from len) (zero? (random 3 rng))) (reverse acc)]
      [else
       (define to (+ from (random (add1 (min 5 (- len from))) rng)))
       (define ins (if (zero? (random 3 rng)) "" (random-text-string rng 6)))
       (if (and (= from to) (string=? ins ""))
           (loop (add1 to) acc)
           (loop to (cons (list from to ins) acc)))])))

(define (apply-specs s specs)
  (for/fold ([s s]) ([r (in-list (reverse specs))]) (oracle-replace s (car r) (cadr r) (caddr r))))

;; For each old character, its index in the new document or #f; built by applying specs to a vector
;; of ids. Returns a function from (pos side) to the new position.
(define (id-map len specs)
  (define ids (for/fold ([v (build-list len values)]) ([r (in-list (reverse specs))])
                (append (take v (car r)) (for/list ([_ (in-string (caddr r))]) #f) (drop v (cadr r)))))
  (define new-index (make-hash))
  (for ([id (in-list ids)] [k (in-naturals)] #:when id) (hash-set! new-index id k))
  (define new-len (length ids))
  (lambda (pos side)
    (if (eq? side 'before)
        (let left ([i (sub1 pos)]) (cond [(< i 0) 0] [(hash-ref new-index i #f) => add1] [else (left (sub1 i))]))
        (let right ([i pos]) (cond [(>= i len) new-len] [(hash-ref new-index i #f) => values] [else (right (add1 i))])))))

