#lang racket/base
;; What a program's recognizers (tree/semantics.rkt) find in a text (layer 2; docs/DESIGN.md section 11, "Text that recognizes things";
;; rally #698). Pure but for what a program's own procedures do, and slow for all it knows: elements/text/recognition.rkt calls it on a thread.
;;
;;   (recognize recognizers string)     -> (listof found), all there are, in the text's order: of two that start together the longer comes first,
;;                                      and then the one whose recognizer does
;;   (found-things (listof found) place)  -> (listof found), with the things in place of their keys, and no two that overlap: the one that comes
;;                                      first counts. On the interface thread, since it asks the kinds (tree/kind.rkt, rally #714). place: see kind-find
;;   (found from to value name by)      value: what the letters stand for. name: what a person would call that. by: the recognizer, where value
;;                                      is a key of its kind and there is no name yet, or #f
;;
;; Names given as a list are found as whole words, all of them in one reading of the text however many there are.
(require "../base/contract.rkt" racket/list "../tree/invoker.rkt" "../tree/kind.rkt" "../tree/semantics.rkt")
(provide (struct-out found)
         (contract-out [recognize (-> (listof recognizer?) string? (listof found?))]
                       [found-things (-> (listof found?) any/c (listof found?))]))

(struct found (from to value name by))

(define (recognize recognizers s)
  (define all
    (append* (for/list ([r (in-list recognizers)])
               ;; an error is told once, and this recognizer then has found nothing here
               (invoke-callback #:default '() #:kind 'semantics #:name 'recognizers #:owner (recognizer-owner r) find-with r s))))
  (define (before? a b)
    (or (< (found-from a) (found-from b)) (and (= (found-from a) (found-from b)) (> (found-to a) (found-to b)))))
  (sort all before?))      ; which keeps the recognizers' order

(define (found-things all place)
  (for/fold ([out '()] [end 0] [failed '()] #:result (reverse out)) ([f (in-list all)] #:when (>= (found-from f) end))
    (define r (found-by f))
    (define thing
      (cond [(not r) f]
            [(memq r failed) #f]
            [else (invoke-callback #:default 'failed #:kind 'semantics #:name 'recognizers #:owner (recognizer-owner r) thing-of f place)]))
    (cond [(found? thing) (values (cons thing out) (found-to f) failed)]
          [else (values out end (if (eq? thing 'failed) (cons r failed) failed))])))      ; an error is told once here too
(define (thing-of f place)
  (define k (recognizer-thing (found-by f)))
  (define thing (kind-find k (found-value f) place))
  (and thing (found (found-from f) (found-to f) thing (kind-label k thing) #f)))

(define (find-with r s)
  (define key (recognizer-key r))
  (for*/list ([at (in-list (places (recognizer-where r) r s))]
              [letters (in-value (substring s (car at) (cdr at)))]
              [v (in-value ((or key (recognizer-thing r)) letters))]
              #:when v)
    (define name (recognizer-name r))
    (when (and key (not (key-data? v)))
      (raise-arguments-error 'recognizer "#:key has to give a key: a string, a symbol, a boolean, a number, or a list of these" "gave" v))
    (found (car at) (cdr at) v (cond [key #f] [name (name v)] [else letters]) (and key r))))

(define (places where r s)
  (cond
    [(regexp? where) (filter (lambda (at) (< (car at) (cdr at))) (regexp-match-positions* where s))]
    [(procedure? where)
     (define n (string-length s))
     (define given (where s))
     (unless (and (list? given)
                  (for/and ([at (in-list given)])
                    (and (pair? at) (exact-nonnegative-integer? (car at)) (exact-nonnegative-integer? (cdr at)) (< (car at) (cdr at)) (<= (cdr at) n))))
       (raise-arguments-error 'recognizer "the procedure has to give a list of places in the string, each (cons from to)" "gave" given))
     given]
    [else (names-in (or (recognizer-index r) (let ([index (index-names where)]) (set-recognizer-index! r index) index)) s)]))

;; ---- many names -------------------------------------------------------------------------------------

;; By the word that a name starts with, or the one character where that is none: the names, the longest first
(define (index-names names)
  (define h (make-hash))
  (for ([n (in-list (remove-duplicates names))])
    (hash-update! h (substring n 0 (start-end n 0)) (lambda (l) (cons n l)) '()))
  (for/hash ([(k l) (in-hash h)]) (values k (sort l > #:key string-length))))
(define (start-end s i)
  (if (word-char? (string-ref s i))
      (let loop ([j (add1 i)]) (if (and (< j (string-length s)) (word-char? (string-ref s j))) (loop (add1 j)) j))
      (add1 i)))
(define (names-in index s)
  (define n (string-length s))
  (define (fits? name i)
    (define end (+ i (string-length name)))
    (and (<= end n)
         (for/and ([c (in-string name)] [d (in-string s i)]) (char=? c d))
         (not (and (< end n) (word-char? (string-ref s end)) (word-char? (string-ref s (sub1 end)))))))
  (let loop ([i 0] [out '()])
    (cond
      [(= i n) (reverse out)]
      [else
       (define next (start-end s i))
       (define name (for/first ([name (in-list (hash-ref index (substring s i next) '()))] #:when (fits? name i)) name))
       (if name
           (let ([end (+ i (string-length name))]) (loop end (cons (cons i end) out)))
           (loop next out))])))
;; Whether a letter beside it makes one word with it. Chinese, Japanese, Thai and their neighbours are written without spaces, so
;; there a name may stand right beside other letters.
(define (word-char? c)
  (define n (char->integer c))
  (and (or (char-alphabetic? c) (char-numeric? c) (char=? c #\_) (memq (char-general-category c) '(mn mc)))
       (not (or (<= #xE00 n #xEFF) (<= #x1000 n #x109F) (<= #x1780 n #x17FF) (<= #x3040 n #x30FF) (<= #x3400 n #x9FFF) (<= #xF900 n #xFAFF) (>= n #x20000)))))

(module+ test
  (require rackunit)
  (define (at rs s) (for/list ([f (in-list (found-things (recognize rs s) 'here))]) (list (found-from f) (found-to f) (found-value f))))
  (define clients (recognizer '("Ada" "Ada Birch" "Birch & Co." "José" "山田") string->symbol))
  (test-case "names are whole words, and the longest counts"
    (check-equal? (at (list clients) "Ada Birch, Adam, Ada's") '((0 9 |Ada Birch|) (17 20 Ada)))
    (check-equal? (at (list clients) "xAda Ada1 _Ada") '())
    (check-equal? (at (list clients) "For Birch & Co.") '((4 15 |Birch & Co.|)))
    (check-equal? (at (list clients) "José José\u0301") '((0 4 José)))
    (check-equal? (at (list clients) "明日山田さん") '((2 4 山田)))
    (check-equal? (at (list clients) "") '()))
  (test-case "a pattern finds what the program knows, and no more"
    (define matters (recognizer #px"M-\\d+" (lambda (s) (and (member s '("M-1" "M-22")) s))))
    (check-equal? (at (list matters) "M-1, M-2, M-22") '((0 3 "M-1") (10 14 "M-22")))
    (check-equal? (at (list (recognizer #rx"x*" values)) "axb") '((1 2 "x")) "nothing is found where the pattern takes no letter"))
  (test-case "of two that overlap the first counts, then the longer, then the first recognizer"
    (define (of p tag) (recognizer p (lambda (s) (cons tag s))))
    (check-equal? (at (list (of #rx"b c" 1) (of #rx"a b" 2)) "a b c") '((0 3 (2 . "a b"))))
    (check-equal? (at (list (of #rx"a" 1) (of #rx"a b" 2)) "a b c") '((0 3 (2 . "a b"))))
    (check-equal? (at (list (of #rx"a" 1) (of #rx"a" 2)) "a b c") '((0 1 (1 . "a")))))
  (test-case "one that fails leaves the others"
    (define told 0)
    (define bad (recognizer (lambda (s) '((0 . 99))) values))
    (parameterize ([current-invoker (lambda (thunk default i) (with-handlers ([exn:fail? (lambda (e) (set! told (add1 told)) default)]) (thunk)))])
      (check-equal? (at (list bad clients) "Ada") '((0 3 Ada))))
    (check-equal? told 1))
  (test-case "a name is what the program calls the thing"
    (check-equal? (map found-name (recognize (list (recognizer '("Ada") values #:name (lambda (v) "Ada Birch"))) "Ada")) '("Ada Birch")))
  (test-case "a kind finds the things for the keys, and one that is gone leaves room for a shorter name (rally #714)"
    (define asked '())
    (define people (kind 'person string? #:label string-upcase #:key values
                         #:find (lambda (key place) (set! asked (cons (list key place) asked)) (and (member key '("ada" "ben")) key))))
    (define rs (list (recognizer '("Ada" "Ada Birch" "Ben" "Eve") people #:key (lambda (s) (and (not (equal? s "Eve")) (string-downcase s)))) (recognizer #rx"Ada" people #:key string-downcase)))
    (define names (recognize rs "Ada Birch, Ben, Eve"))
    (check-equal? asked '() "the letters give keys, and no thing is looked for yet")
    (check-equal? (map (lambda (f) (list (found-from f) (found-to f) (found-value f) (found-name f))) (found-things names 'here)) '((0 3 "ada" "ADA") (11 14 "ben" "BEN")))
    (check-equal? asked '(("ben" here) ("ada" here) ("ada birch" here))))
  (test-case "a kind that fails, and a #:key that gives no key, are told once and leave the others"
    (define told '())
    (define (names . rs)
      (set! told '())
      (parameterize ([current-invoker (lambda (thunk default i) (with-handlers ([exn:fail? (lambda (e) (set! told (cons (exn-message e) told)) default)]) (thunk)))])
        (at (append rs (list (recognizer #rx"Ada" string->symbol))) "Ben Ben Ada")))
    (define broken (kind 'person string? #:key values #:find (lambda (key place) (error "broken"))))
    (check-equal? (names (recognizer '("Ben") broken)) '((8 11 Ada)))
    (check-equal? told '("broken"))
    (check-equal? (names (recognizer '("Ben") broken #:key (lambda (s) (vector s)))) '((8 11 Ada)))
    (check-regexp-match #rx"#:key has to give a key" (car told))
    (check-equal? (length told) 1)))
