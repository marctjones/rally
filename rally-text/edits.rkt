#lang racket/base
;; Text edits and patches: an `edit` replaces the characters [start, end) of an OLD text by `text`;
;; a patch is a list of them, sorted and non-overlapping. Nothing here knows a format. A
;; format's library can return them from its edit operations, and an editor applies them as one undo step.
;;
;; Not part of main.rkt on purpose: `map-position` is a common name (Rackmac's API has one, for markers), so a
;; module requiring both would see two bindings. rally/text gives these names (#475), rally/editor does not.
;;
;;   normalize-edits  sort, merge insertions at one point, drop an edit that changes nothing,
;;                    raise on overlap
;;   apply-edits      the new string
;;   map-position     where a position of the old text lands in the new one
(require racket/contract/base)
(provide (contract-out
          [struct edit ([start exact-nonnegative-integer?] [end exact-nonnegative-integer?] [text string?])]
          [apply-edits (-> string? (listof edit?) string?)]
          [normalize-edits (-> string? (listof edit?) (listof edit?))]
          [map-position (->* ((listof edit?) exact-nonnegative-integer?) ((or/c 'after 'before))
                             exact-nonnegative-integer?)]))

(struct edit (start end text) #:transparent)

;; Sorted by (start, end) (stable, so insertions at one point keep their order and merge),
;; with no-ops dropped. Edits that overlap or are not inside the text are the caller's mistake: they raise.
(define (normalize-edits text es)
  (for ([e (in-list es)])
    (unless (<= (edit-start e) (edit-end e) (string-length text))
      (raise-arguments-error 'normalize-edits "an edit is not inside the text" "edit" e "length" (string-length text))))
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
      (raise-arguments-error 'normalize-edits "two edits overlap" "edit" a "edit" b)))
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

;; Where position `pos` of the old text lands in the new one: the same place changes-map-pos (changes.rkt)
;; gives for the same edits. An insertion exactly at `pos`, or a replacement of a range that holds `pos` or has
;; it at an edge, puts it after the new text with bias 'after and before it with 'before. Edits that touch
;; count as one, as they do in a change set.
(define (map-position edits pos [bias 'after])
  (let loop ([es edits] [delta 0])
    (cond
      [(or (null? es) (< pos (edit-start (car es)))) (+ pos delta)]
      [else
       (define start (edit-start (car es)))
       (define-values (end added rest) (touching-run es))
       (if (<= pos end)
           (+ start delta (if (eq? bias 'after) added 0))
           (loop rest (+ delta (- added (- end start)))))])))

;; The first of `edits` and those after it that touch one another: where they end in the old text, how
;; many characters they put in, and the edits after them.
(define (touching-run edits)
  (let loop ([es (cdr edits)] [end (edit-end (car edits))] [added (string-length (edit-text (car edits)))])
    (if (and (pair? es) (= (edit-start (car es)) end))
        (loop (cdr es) (edit-end (car es)) (+ added (string-length (edit-text (car es)))))
        (values end added es))))
