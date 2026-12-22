#lang racket/base
;; Finding and replacing in a text (rally #285). A search is a value, and what it finds is asked of any text: nothing here
;; keeps a place or makes a string of the whole text.
;;
;;   (text-search "cat" #:case? #f #:whole-word? #f #:regexp? #f)
;;   (search-next s t pos)       the first match that starts at pos or after it, else the first of all: (cons from to), or #f
;;   (search-previous s t pos)   the last match that ends at pos or before it, else the last of all
;;   (search-matches s t #:from a #:to b)       those inside [a, b], in order
;;   (search-count s t #:from a #:to b)         how many
;;   (search-match? s t from to)                whether that range is one, as a selection is before it is replaced
;;   (search-replacements s t with #:from a #:to b)   the changes that replace each, for one transaction
;;   (search-error s)            what is wrong with a pattern, or #f. Such a search, like one for "", finds nothing: a
;;                               person types a pattern a character at a time
;;
;; Matches do not overlap: the next one starts where one ends or later. An empty match of a pattern is none. A pattern is
;; matched a line at a time, so ^ and $ are the ends of a line, and no match runs over a line break; plain text may hold
;; one. In a replacement for a pattern, \1 is what the first group matched, \0 the whole match, \n a line break, \t a tab
;; and \\ a backslash.
(require racket/contract/base racket/list "rope.rkt")
(define position/c exact-nonnegative-integer?)
(define match/c (cons/c position/c position/c))
(provide
 (contract-out
  [text-search (->* (string?) (#:case? any/c #:whole-word? any/c #:regexp? any/c) text-search?)]
  [text-search? (-> any/c boolean?)]
  [text-search-query (-> text-search? string?)]
  [search-error (-> text-search? (or/c #f string?))]
  [search-next (-> text-search? rope? position/c (or/c #f match/c))]
  [search-previous (-> text-search? rope? position/c (or/c #f match/c))]
  [search-matches (->* (text-search? rope?) (#:from position/c #:to position/c) (listof match/c))]
  [search-count (->* (text-search? rope?) (#:from position/c #:to position/c) exact-nonnegative-integer?)]
  [search-match? (-> text-search? rope? position/c position/c boolean?)]
  [search-replacements (->* (text-search? rope? string?) (#:from position/c #:to position/c)
                            (listof (list/c position/c position/c string?)))]))

;; pattern: the regular expression, or #f for plain text or a pattern that is none; error: then why, or #f.
(struct search (query case? whole-word? pattern error) #:transparent #:reflection-name 'text-search)
(define (text-search query #:case? [case? #f] #:whole-word? [whole-word? #f] #:regexp? [regexp? #f])
  (define-values (pattern error)
    (if regexp?
        (with-handlers ([exn:fail? (lambda (e) (values #f (regexp-replace #rx"^[^:]*: " (exn-message e) "")))])
          (define exact (pregexp query))   ; made alone first: a stray ) must not close the group around it
          (values (if case? exact (pregexp (string-append "(?i:" query ")"))) #f))
        (values #f #f)))
  (search query (and case? #t) (and whole-word? #t) pattern error))
(define text-search? search?)
(define text-search-query search-query)

;; ---- a stretch of the text ----------------------------------------------------------------------------

;; What was found: where, and for a pattern what each of its groups matched, the whole first.
(struct hit (from to groups))

;; The matches that start in [at, end), end at `to` or before it and do not overlap, and where to go on: end, or the end
;; of the last one when that is later.
(define (stretch s t at end to)
  (define hits
    (cond [(or (string=? (search-query s) "") (search-error s)) '()]
          [(search-pattern s) (pattern-stretch s t at end to)]
          [else (plain-stretch s t at end to)]))
  (values hits (if (null? hits) end (max end (hit-to (last hits))))))

(define (plain-stretch s t at end to)
  (define query (search-query s))
  (define n (string-length query))
  (define read-to (min to (+ end n -1)))
  (define str (rope-ref-string t at read-to))
  ;; one character for one, so a place in what is compared is a place in the text
  (define same? (if (search-case? s) char=? (lambda (a b) (or (char=? a b) (char=? (char-foldcase a) (char-foldcase b))))))
  (define first-char (string-ref query 0))
  (define (query-at? i) (for/and ([q (in-string query 1)] [c (in-string str (add1 i))]) (same? q c)))
  (define most (- (min end (- read-to n -1)) at))
  (let loop ([i 0] [found '()])
    (cond
      [(>= i most) (reverse found)]
      [(and (same? first-char (string-ref str i)) (query-at? i)
            (or (not (search-whole-word? s)) (whole-word? t (+ at i) (+ at i n))))
       (loop (+ i n) (cons (hit (+ at i) (+ at i n) #f) found))]
      [else (loop (add1 i) found)])))

;; How much of a very long line is read on each side of the part asked about.
(define reach 10000)
(define (pattern-stretch s t at end to)
  (for*/list ([line (in-list (rope-lines-in t at end))]
              [start (in-value (max at (vector-ref line 1)))]
              #:when (< start (min end (vector-ref line 2)))
              [before (in-value (max (vector-ref line 1) (- start reach)))]
              [after (in-value (min (vector-ref line 2) (+ (max start end) reach)))]
              [str (in-value (rope-ref-string t before after))]
              [groups (in-list (regexp-match-positions* (search-pattern s) str (- start before) #f
                                                        (string->bytes/utf-8 (substring str 0 (- start before))) #:match-select values))]
              [from (in-value (+ before (caar groups)))]
              [stop (in-value (+ before (cdar groups)))]
              #:when (and (< from stop) (< from end) (<= stop to)
                          (or (not (search-whole-word? s)) (whole-word? t from stop))))
    (hit from stop (for/list ([g (in-list groups)]) (if g (substring str (car g) (cdr g)) "")))))

;; Whether neither end of a range is inside a word: letters, digits, marks and _, of any script.
(define (whole-word? t from to)
  (define (word-char? c) (or (char-alphabetic? c) (char-numeric? c) (char=? c #\_) (memq (char-general-category c) '(mn mc me))))
  (define (inside? pos) (and (< 0 pos (rope-length t)) (word-char? (rope-char-ref t (sub1 pos))) (word-char? (rope-char-ref t pos))))
  (not (or (inside? from) (inside? to))))

;; ---- the whole text, a stretch at a time ----------------------------------------------------------------

;; Small ones first: what is looked for is often near.
(define shortest 1000) (define longest 64000)
(define (longer width) (min longest (* 2 width)))

;; Calls (f hits acc) for each stretch of [from, to].
(define (fold-stretches s t from to f init)
  (define end (min to (rope-length t)))
  (let loop ([at from] [width longest] [acc init])
    (cond [(>= at end) acc]
          [else (define-values (hits next) (stretch s t at (min end (+ at width)) end))
                (loop next width (f hits acc))])))

;; The first match that starts in [from, until).
(define (first-hit s t from until)
  (let loop ([at from] [width shortest])
    (cond
      [(< at until)
       (define-values (hits next) (stretch s t at (min until (+ at width)) (rope-length t)))
       (if (pair? hits) (car hits) (loop next (longer width)))]
      [else #f])))

;; The last match in [0, to]. Each stretch begins with a line where it can, so matches are told apart as they are from
;; the start; what starts in one may end in the one after it.
(define (last-hit s t to)
  (let loop ([end to] [width shortest])
    (cond
      [(> end 0)
       (define near (max 0 (- end width)))
       (define line (rope-line->offset t (rope-offset->line t near)))
       (define at (if (< (- near line) reach) line near))
       (define-values (hits _next) (stretch s t at end to))
       (if (pair? hits) (last hits) (loop at (longer width)))]
      [else #f])))

(define (place h) (and h (cons (hit-from h) (hit-to h))))
(define (search-next s t pos)
  (define len (rope-length t))
  (place (or (first-hit s t (min pos len) len) (first-hit s t 0 (min pos len)))))
(define (search-previous s t pos)
  (define len (rope-length t))
  (place (or (last-hit s t (min pos len)) (last-hit s t len))))

(define (hits-in s t from to) (append* (reverse (fold-stretches s t from (or to (rope-length t)) cons '()))))
(define (search-matches s t #:from [from 0] #:to [to #f]) (map place (hits-in s t from to)))
(define (search-count s t #:from [from 0] #:to [to #f])
  (fold-stretches s t from (or to (rope-length t)) (lambda (hits n) (+ n (length hits))) 0))
(define (search-match? s t from to)
  (and (< from to (add1 (rope-length t)))
       (equal? (place (first-hit s t from (add1 from))) (cons from to))))

(define (search-replacements s t with #:from [from 0] #:to [to #f])
  (for/list ([h (in-list (hits-in s t from to))])
    (list (hit-from h) (hit-to h) (if (hit-groups h) (filled with (hit-groups h)) with))))
(define (filled with groups)
  (regexp-replace* #rx"\\\\([0-9nt\\])" with
                   (lambda (_all what)
                     (case what
                       [("\\") "\\"] [("n") "\n"] [("t") "\t"]
                       [else (define i (string->number what)) (if (< i (length groups)) (list-ref groups i) "")]))))
