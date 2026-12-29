#lang racket/base
;; The tables of lists that a document begins with, and the items that its paragraphs are by them.
(require racket/list racket/string "../breaks.rkt"
         "units.rkt" "group.rkt")
(provide new-list-table list-word! list-done! level-shows! new-counting settled!)

;; ---- reading: lists ---------------------------------------------------------------------------------------------------

;; What the tables say so far. levels: of the list that is read, (cons marker (cons format first-number)), the last one first. lists: listid -> a vector
;; of its levels. override?: an entry of the second table is read, not a list. overrides: ls -> (cons listid (hash level -> first-number)). id: of the list that an entry of the second table is for.
(struct list-table (levels lists overrides id override?) #:mutable)
(define (new-list-table) (list-table '() (hash) (hash) #f #f))
(define most-lists 5000)
;; A word of the tables.
(define (list-word! t word num)
  (define (level! proc)
    (when (pair? (list-table-levels t)) (set-list-table-levels! t (cons (proc (car (list-table-levels t))) (cdr (list-table-levels t))))))
  (case word
    [("list" "listoverride") (set-list-table-levels! t '()) (set-list-table-id! t #f) (set-list-table-override?! t (string=? word "listoverride"))]
    [("listlevel" "lfolevel") (when (< (length (list-table-levels t)) most-levels) (set-list-table-levels! t (cons (list 'decimal #f #f) (list-table-levels t))))]
    [("levelnfc" "levelnfcn")
     (define marker (for/or ([kind (in-list list-kinds)]) (and (eqv? (cdr kind) num) (car kind))))
     (level! (lambda (l) (cons (or marker (if (eqv? num 255) 'none 'decimal)) (cdr l))))]
    [("levelstartat") (level! (lambda (l) (list (car l) (cadr l) (max 0 (min 1000000 (or num 1))))))]
    [("listid") (set-list-table-id! t num)]
    [("ls")
     (when (and num (< (hash-count (list-table-overrides t)) most-lists))
       (set-list-table-overrides! t (hash-set (list-table-overrides t) num
                                              (cons (list-table-id t)
                                                    (for/hasheqv ([l (in-list (reverse (list-table-levels t)))] [i (in-naturals)] #:when (caddr l)) (values i (caddr l)))))))]
    [else (void)]))
;; At the end of a group in the first table: a list that has its id is done.
(define (list-done! t)
  (define id (list-table-id t))
  (when (and id (not (list-table-override? t)) (pair? (list-table-levels t)) (< (hash-count (list-table-lists t)) most-lists))
    (set-list-table-lists! t (hash-set (list-table-lists t) id (list->vector (reverse (list-table-levels t)))))
    (set-list-table-levels! t '())
    (set-list-table-id! t #f)))
;; chars: how many there are, and they, with the levels whose numbers are shown as characters from 0 to 8.
(define (level-shows! t chars)
  (define levels (list-table-levels t))
  (when (and (pair? levels) (pair? chars))
    (define shown (take (cdr chars) (min (length (cdr chars)) (char->integer (car chars)))))
    (define s (string-append* (for/list ([ch (in-list shown)]) (if (char<=? ch #\u8) (format "%~a" (add1 (char->integer ch))) (string ch)))))
    (define l (car levels))
    (define usual? (if (eq? (car l) 'bullet)
                       ;; a letter is one of a font of pictures, or Word's "o"
                       (not (and (= (string-length s) 1)
                                 (let ([ch (string-ref s 0)]) (not (or (char-alphabetic? ch) (char-numeric? ch) (char-whitespace? ch) (eq? (char-general-category ch) 'co) (char=? ch #\u2022))))))
                       (string=? s (format "%~a." (length levels)))))
    (set-list-table-levels! t (cons (list (car l) (and (not usual?) (paragraph-attribute? 'list-format s) s) (caddr l)) (cdr levels)))))

;; Where the counting of items is. numbers: (cons listid level) -> the last number. last: level -> the last number of any list. begun: the ls that
;; were seen. more?: the paragraph goes on after a line's end inside it.
(struct counting (numbers last begun more?) #:mutable)
(define (new-counting) (counting (hash) (hasheqv) (hasheqv) #f))
;; The attributes of a paragraph that ends, or of a line in one, as rich text has them. It counts the item.
(define (settled! attributes t c line?)
  (define plain (without attributes reading-keys))
  (define-values (ls level) (values (hash-ref attributes 'ls #f) (hash-ref attributes 'ilvl 0)))
  (cond
    [(not ls) (set-counting-more?! c #f) plain]
    [else
     (define said (let ([a (hash-remove plain 'indent-first)]) (if (eqv? (hash-ref a 'indent-start #f) (/ (* list-indent (add1 level)) twips)) (hash-remove a 'indent-start) a)))
     (define item (hash-set said 'list-level (add1 level)))
     (define override (hash-ref (list-table-overrides t) ls (cons ls (hasheqv))))
     (define levels (hash-ref (list-table-lists t) (car override) (vector)))
     (define-values (marker format start) (apply values (if (< level (vector-length levels)) (vector-ref levels level) '(bullet #f 1))))
     (define shown (if format (hash-set item 'list-format format) item))
     (define more? (counting-more? c))
     (set-counting-more?! c line?)
     (cond
       ;; LibreOffice puts headings in a list that shows and moves nothing (#433)
       [(and (eq? marker 'none) (not more?) (not (hash-ref plain 'indent-start #f))) plain]
       [(or more? (eq? marker 'none)) (hash-set item 'list-marker 'none)]
       [(eq? marker 'bullet) shown]
       [else
        (define id (car override))
        (define begins (and (not (hash-ref (counting-begun c) ls #f)) (hash-ref (cdr override) level #f)))
        (define before (and (not begins) (hash-ref (counting-numbers c) (cons id level) #f)))
        (define number (if before (add1 before) (or begins start 1)))
        (define on? (and before (eqv? (hash-ref (counting-last c) level #f) before)))
        (set-counting-begun! c (hash-set (counting-begun c) ls #t))
        (set-counting-numbers! c (for/fold ([numbers (hash-set (counting-numbers c) (cons id level) number)]) ([l (in-range (add1 level) most-levels)])
                                   (hash-remove numbers (cons id l))))
        (set-counting-last! c (hash-set (counting-last c) level number))
        (hash-set* shown 'list-marker marker 'list-start (if on? 'continue number))])]))
