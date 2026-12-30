#lang racket/base
;; Passes to paid texts. A subscriber makes one for a program: for some places, so many texts, so many days. The program never gets what the
;; subscriber signs in with, and a pass can be ended by itself. Of a pass the site keeps a digest and how many texts are left, and not which were read.
(require racket/contract/base racket/match racket/random racket/string file/sha1 "item.rkt")
(provide
 (contract-out
  [passes? (-> any/c boolean?)]
  [new-passes (-> (-> string? (or/c #f string?)) passes?)]                       ; what somebody signs in with, to who that is
  [passes-reader (-> passes? string? (or/c #f string?))]
  [struct pass ([reader string?] [under path/c] [left exact-nonnegative-integer?] [expires exact-integer?])]
  [make-pass! (-> passes? string? path/c (integer-in 1 100) (integer-in 0 90) string?)]
  [passes-of (-> passes? string? (listof (cons/c string? pass?)))]                ; each with a short name to end it by
  [end-pass! (-> passes? string? string? void?)]
  [pass-good? (-> passes? string? boolean?)]
  [find-pass (-> passes? string? (or/c #f pass?))]                                 ; what it is good for, where it still is
  [use-pass! (-> passes? string? path/c (or/c exact-nonnegative-integer? string?))]))   ; how many are left, or why not

(struct passes (sign-in all lock))                    ; all: a pass's digest -> pass
(struct pass (reader under left expires) #:transparent)
(define (new-passes sign-in) (passes sign-in (make-hash) (make-semaphore 1)))
(define (passes-reader ps word) ((passes-sign-in ps) word))
(define-syntax-rule (locked ps e ...) (call-with-semaphore (passes-lock ps) (lambda () e ...)))
(define (key-of token) (digest-of (string->bytes/utf-8 token)))
(define (name-of key) (substring key 7 15))
(define (over? p) (<= (pass-expires p) (current-seconds)))

(define (make-pass! ps reader under count days)
  (define token (bytes->hex-string (crypto-random-bytes 24)))
  (locked ps (hash-set! (passes-all ps) (key-of token) (pass reader under count (+ (current-seconds) (* days 24 60 60)))))
  token)
(define (passes-of ps reader)
  (locked ps (for/list ([(k p) (in-hash (passes-all ps))] #:when (and (equal? reader (pass-reader p)) (not (over? p)))) (cons (name-of k) p))))
(define (end-pass! ps reader name)
  (locked ps (for ([(k p) (in-hash (hash-copy (passes-all ps)))] #:when (and (equal? reader (pass-reader p)) (equal? name (name-of k)))) (hash-remove! (passes-all ps) k))))
(define (good ps token) (define p (hash-ref (passes-all ps) (key-of token) #f)) (and p (not (over? p)) p))
(define (find-pass ps token) (locked ps (good ps token)))
(define (pass-good? ps token) (locked ps (and (good ps token) #t)))
(define (use-pass! ps token path)
  (locked ps
    (define p (good ps token))
    (cond [(not p) "This pass is not known, or is over."]
          [(not (or (equal? "/" (pass-under p)) (equal? path (pass-under p)) (string-prefix? path (string-append (pass-under p) "/")))) "This pass is not for that place."]
          [(zero? (pass-left p)) "This pass is used up."]
          [else (define left (sub1 (pass-left p)))
                (hash-set! (passes-all ps) (key-of token) (struct-copy pass p [left left]))
                left])))
