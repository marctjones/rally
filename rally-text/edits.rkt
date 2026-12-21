#lang racket/base
;; Text edits and patches: an `edit` replaces the characters [start, end) of an OLD text by `text`;
;; a patch is a list of them, sorted and non-overlapping. Nothing here knows a format. A
;; format's library can return them from its edit operations, and an editor applies them as one undo step.
;;
;; Not part of main.rkt on purpose: `map-position` is a common name (Rackmac's API has one, for markers), so a
;; module requiring both would see two bindings. Require this file by its path.
;;
;;   normalize-edits  sort, merge insertions at one point, drop an edit that changes nothing,
;;                    raise on overlap
;;   apply-edits      the new string
;;   map-position     where a position of the old text lands in the new one
(require racket/contract/base)
(provide (struct-out edit)
         (contract-out
          [apply-edits (-> string? (listof edit?) string?)]
          [normalize-edits (-> string? (listof edit?) (listof edit?))]
          [map-position (->* ((listof edit?) exact-nonnegative-integer?) ((or/c 'after 'before))
                             exact-nonnegative-integer?)]))

(struct edit (start end text) #:transparent)

;; Sorted by (start, end) (stable, so insertions at one point keep their order and merge),
;; with no-ops dropped. Overlap would be a bug in whoever made the edits: it raises.
(define (normalize-edits text es)
  (define sorted
    (sort (filter (lambda (e) (not (equal? (substring text (edit-start e) (edit-end e)) (edit-text e)))) es)
          (lambda (a b) (or (< (edit-start a) (edit-start b))
                            (and (= (edit-start a) (edit-start b)) (< (edit-end a) (edit-end b)))))))
  (define merged
    (let loop ([es sorted] [acc '()])
      (cond
        [(null? es) (reverse acc)]
        [(and (pair? acc)
              (let ([a (car acc)] [b (car es)])
                (= (edit-start a) (edit-end a) (edit-start b) (edit-end b))))
         (loop (cdr es) (cons (edit (edit-start (car acc)) (edit-end (car acc))
                                    (string-append (edit-text (car acc)) (edit-text (car es))))
                              (cdr acc)))]
        [else (loop (cdr es) (cons (car es) acc))])))
  (for ([a (in-list merged)] [b (in-list (if (null? merged) '() (cdr merged)))])
    (when (> (edit-end a) (edit-start b))
      (error 'normalize-edits "internal error: overlapping edits ~a ~a" a b)))
  merged)

;; The new text: `edits` sorted and non-overlapping, offsets into `text`.
(define (apply-edits text edits)
  (define out (open-output-string))
  (let loop ([pos 0] [es edits])
    (cond
      [(null? es) (write-string text out pos)]
      [else
       (define e (car es))
       (write-string text out pos (edit-start e))
       (write-string (edit-text e) out)
       (loop (edit-end e) (cdr es))]))
  (get-output-string out))

;; Where position `pos` of the old text lands in the new one. An insertion exactly at `pos`, or
;; a replacement of a range holding `pos`, puts it after the new text with bias 'after and
;; before it with 'before.
(define (map-position edits pos [bias 'after])
  (let loop ([es edits] [delta 0])
    (cond
      [(null? es) (+ pos delta)]
      [else
       (define e (car es))
       (define s (edit-start e)) (define en (edit-end e)) (define n (string-length (edit-text e)))
       (cond
         [(< pos s) (+ pos delta)]
         [(or (> pos en) (and (= pos en) (< s en))) (loop (cdr es) (+ delta (- n (- en s))))]
         [else (+ s delta (if (eq? bias 'after) n 0))])])))
