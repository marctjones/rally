#lang racket/base
;; The texts of rows, those out of view too (layer 1; docs/DESIGN.md §7; rally #466). A virtualised view gives assistive
;; technology the rows in view alone. What needs the others, to copy the rows chosen (#409) or to read a window as one text
;; (#446), asks its type's #:row-texts hook:
;;
;;   #:row-texts (el which -> row-texts or #f)    which: 'all, every row that could be scrolled to, or 'chosen, those selected
;;
;;   (row-texts count key cells)   how many there are; (key i), what names row i, the same as its node's key; (cells i), its text as
;;                                 a list of strings, one for each column, made when it is asked for, so whoever needs the first
;;                                 few reads no more. They hold until the rows change
;;   (row-texts-line texts i)      row i on a line, a tab between its cells
;;   (element-row-texts el which)  what el's type gives, or #f for one that has no rows
;;   (row-texts->string texts)     all of them, a line each
(require "../base/contract.rkt" racket/string "element.rkt")
(provide (contract-out
          [struct row-texts ([count exact-nonnegative-integer?] [key (-> exact-nonnegative-integer? any/c)]
                             [cells (-> exact-nonnegative-integer? (listof string?))])]
          [row-texts-line (-> row-texts? exact-nonnegative-integer? string?)]
          [element-row-texts (-> element? (or/c 'all 'chosen) (or/c #f row-texts?))]
          [row-texts->string (-> row-texts? string?)]))

(struct row-texts (count key cells))
(define (row-texts-line texts i) (string-join ((row-texts-cells texts) i) "\t"))
(define (element-row-texts el which)
  (define t (element-type el))
  (and (element-type-row-texts t)
       (call-hook el semantics row-texts element-type-row-texts #f #:check (lambda (v) (or (not v) (row-texts? v))) which)))
(define (row-texts->string texts)
  (string-join (for/list ([i (in-range (row-texts-count texts))]) (row-texts-line texts i)) "\n"))
