#lang racket/base
;; What a site holds: for each path its editions, the newest first. It is one immutable value, and knows of no way of serving it.
(require racket/contract/base racket/list racket/match racket/string "item.rkt" "sign.rkt")
(provide
 (contract-out
  [struct edition ([item item?] [signature bytes?] [full (or/c #f bytes?)])]           ; full: the whole of a paid text. Only who may have it gets it
  [struct library ([site string?] [key string?] [all (hash/c path/c (non-empty-listof edition?) #:immutable #t)])]
  [new-library (-> string? secret? library?)]
  [publish (->* (library? secret? item?) ((or/c #f bytes?)) library?)]
  [library-newest (-> library? any/c (or/c #f edition?))]
  [library-edition (-> library? any/c (or/c #f exact-positive-integer?) (or/c #f edition?))]     ; #f: the newest
  [library-history (-> library? path/c (listof edition?))]
  [library-items (-> library? (listof item?))]                                                   ; the newest of each that can be read
  [library-for (-> library? (listof string?) library?)]
  [library-only (-> library? (listof path/c) library?)]
  [struct heading ([words string?])] [struct note ([words string?])] [struct entry ([item item?])] [struct outside ([address string?] [words string?])]
  [menu-lines (-> library? item? (listof (or/c heading? note? entry? outside?)))]
  [find-items (->* (library? string?) (path/c) (listof item?))]
  [changes (-> library? (listof item?))]))

(struct edition (item signature full) #:transparent)
(struct library (site key all) #:transparent)
(struct heading (words) #:transparent)
(struct note (words) #:transparent)
(struct entry (item) #:transparent)
(struct outside (address words) #:transparent)

(define (new-library site secret) (library site (public-key secret) (hash)))
(define (publish lib secret i [full #f])
  (define path (item-path i))
  (define before (hash-ref (library-all lib) path '()))
  (define (wrong why) (raise-user-error 'publish "~a: ~a" path why))
  (unless (equal? (item-site i) (library-site lib)) (wrong "it is for another site"))
  (unless (= (item-version i) (add1 (length before))) (wrong "its version is not the next one"))
  (unless (equal? (item-field i "Full") (and full (digest-of full))) (wrong "Full is not the digest of the whole text"))
  (unless (equal? (item-field i "Full-size") (and full (number->string (bytes-length full)))) (wrong "Full-size is wrong"))
  (when (pair? before)
    (unless (equal? (item-field i "Previous") (item-digest (edition-item (first before)))) (wrong "Previous is not the version before")))
  ;; What is signed is given out whole, so a menu must not name what its own readers may not know of. Leaving a line out would break the signature.
  (define after (hash-set (library-all lib) path (list (edition i #"" full))))
  (for* ([es (in-hash-values after)] [m (in-value (edition-item (first es)))] #:when (equal? "menu" (item-type m))
         [p (in-list (regexp-match* #px"(?m:^=> (/\\S*)$)" (item-body m) #:match-select cadr))] [named (in-value (hash-ref after p #f))] #:when named)
    (unless (subset? (readers m) (readers (edition-item (first named)))) (wrong (format "~a names ~a, which not all of its readers may see" (item-path m) p))))
  (define comment (format "~a~a version ~a" (item-site i) path (item-version i)))
  (struct-copy library lib [all (hash-set (library-all lib) path (cons (edition i (sign secret (item-bytes i) comment) full) before))]))

;; #f in it stands for everybody
(define (readers i) (define r (item-field i "Readers")) (if r (string-split r ", ") '(#f)))
(define (subset? who among) (or (and (member #f among) #t) (andmap (lambda (r) (and (member r among) #t)) who)))
(define (state e) (item-field (edition-item e) "State"))
(define (library-newest lib path) (match (hash-ref (library-all lib) path #f) [(cons e _) e] [_ #f]))
(define (library-history lib path) (hash-ref (library-all lib) path '()))
;; Where the newest says that an item is removed, that is all there is of it.
(define (library-edition lib path version)
  (define newest (library-newest lib path))
  (cond [(or (not newest) (not version)) newest]
        [(equal? "removed" (state newest)) newest]
        [else (findf (lambda (e) (= version (item-version (edition-item e)))) (library-history lib path))]))
(define (library-items lib)
  (sort (for/list ([es (in-hash-values (library-all lib))] #:unless (equal? "removed" (state (first es)))) (edition-item (first es))) string<? #:key item-path))

;; What some readers get to see. What is not in it is nowhere: in no menu, no search, no list of changes, and at no address.
(define (keep lib may?) (struct-copy library lib [all (for/hash ([(p es) (in-hash (library-all lib))] #:when (may? p (edition-item (first es)))) (values p es))]))
(define (library-for lib who)
  (keep lib (lambda (_ i) (ormap (lambda (r) (or (not r) (member r who))) (readers i)))))
(define (under? path top) (or (equal? top "/") (equal? path top) (string-prefix? path (string-append top "/"))))
;; A task's own view: some places and what is below them
(define (library-only lib tops) (keep lib (lambda (p _) (ormap (lambda (t) (under? p t)) tops))))

;; A menu says only what is in it, line by line. What an entry is called, and what else is told of it, comes from the entry's own item.
(define (menu-lines lib i)
  (filter values
    (for/list ([l (in-list (string-split (item-body i) "\n"))])
      (match l
        [(regexp #px"^# (.+)$" (list _ words)) (heading words)]
        [(regexp #px"^=> (/\\S*)$" (list _ path)) (define e (library-newest lib path)) (and e (not (equal? "removed" (state e))) (entry (edition-item e)))]
        [(regexp #px"^=> ((?:https|gemini|gopher)://\\S+) (.+)$" (list _ address words)) (outside address words)]
        [_ (note l)]))))

(define (find-items lib query [top "/"])
  (define words (string-split (string-foldcase query)))
  (define (has? s) (define f (string-foldcase s)) (andmap (lambda (w) (string-contains? f w)) words))
  (define (rank i) (cond [(has? (item-field i "Title")) 0] [(has? (string-append (item-field i "Title") " " (item-field i "Abstract"))) 1] [else 2]))
  (if (null? words) '()
      (sort (for/list ([i (in-list (library-items lib))] #:when (and (under? (item-path i) top) (has? (string-append (item-field i "Title") " " (item-field i "Abstract") " " (item-body i))))) i)
            < #:key rank)))
(define (changes lib) (sort (for/list ([es (in-hash-values (library-all lib))]) (edition-item (first es))) string>? #:key (lambda (i) (item-field i "Date"))))
