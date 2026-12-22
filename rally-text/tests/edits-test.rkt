#lang racket/base
;; Edits and patches over strings: normalizing, applying and mapping, against the string oracle and
;; against the change set the same edits make.
(require rackunit racket/list "../edits.rkt" "../changes.rkt" "gen.rkt")

(define (contract-error rx) (lambda (e) (and (exn:fail:contract? e) (regexp-match? rx (exn-message e)))))

(test-case "a patch is sorted, merged and without edits that change nothing"
  (check-equal? (normalize-edits "Hello world" (list (edit 6 11 "there") (edit 0 0 ">") (edit 0 0 "-") (edit 2 3 "l")))
                (list (edit 0 0 ">-") (edit 6 11 "there"))))

(test-case "edits that overlap, or are not inside the text, are the caller's mistake (#161)"
  (check-exn (contract-error #rx"normalize-edits: two edits overlap")
             (lambda () (normalize-edits "Hello world" (list (edit 0 5 "a") (edit 3 8 "b")))))
  (for ([e (list (edit 3 9 "x") (edit 9 9 "x") (edit 3 2 "x"))])
    (check-exn (contract-error #rx"normalize-edits: an edit is not inside the text")
               (lambda () (normalize-edits "Hello" (list e)))))
  (check-exn exn:fail:contract? (lambda () (edit -1 2 "x"))))

(test-case "map-position at the edges of a replaced range (#161)"
  (define p (list (edit 2 4 "xyz")))
  (check-equal? (for/list ([pos '(1 2 3 4 5)]) (map-position p pos 'before)) '(1 2 2 2 6))
  (check-equal? (for/list ([pos '(1 2 3 4 5)]) (map-position p pos 'after)) '(1 5 5 5 6)))

(test-case "property: a patch applies and maps as the change set of the same edits does"
  (run-property "edits" #:seed 51 #:runs 400
    (lambda (rng run)
      (define s (random-text-string rng 30))
      (define len (string-length s))
      (define specs (random-specs rng len #:touching? #t))
      (define es (for/list ([sp (in-list specs)]) (apply edit sp)))
      (define cs (changes len specs))
      (check-equal? (apply-edits s es) (apply-specs s specs))
      (check-equal? (apply-edits s (normalize-edits s es)) (apply-specs s specs))
      ;; in any order, when none touch: insertions at one point keep the order they are given in
      (define apart (random-specs rng len))
      (check-equal? (apply-edits s (normalize-edits s (shuffle (for/list ([sp (in-list apart)]) (apply edit sp)))))
                    (apply-specs s apart))
      (for* ([pos (in-range (add1 len))] [side '(before after)])
        (check-equal? (map-position es pos side) (changes-map-pos cs pos #:side side))))))
