#lang racket/base
;; Looks up what a text cites, whoever or whatever wrote it:   racket check.rkt [--pass-file FILE] FOLDER ANSWER
;; For each SITE/PATH@VERSION sha256:... it says whether that version is there, is signed and has that digest, and whether it still is the newest.
(require racket/contract/base racket/cmdline racket/file racket/list racket/match racket/string "item.rkt" "client.rkt" "ask.rkt")
(provide (contract-out [check-citations (-> string? (hash/c string? site?) (listof (list/c string? (or/c 'good 'old 'wrong) string?)))]))        ; the sites by their names

(define (check-citations text sites)
  (for/list ([m (in-list (remove-duplicates (regexp-match* #px"([a-z0-9][a-z0-9.-]*)(/[a-z0-9._/-]*)@([1-9][0-9]{0,8}) (sha256:[0-9a-f]{64})" text #:match-select values)))])
    (match-define (list all name path n digest) m)
    (define s (hash-ref sites name #f))
    (define short (format "~a~a@~a" name path n))
    (cond
      [(not s) (list short 'wrong "nobody gave a key for this site")]
      [else
       (with-handlers ([exn:fail? (lambda (e) (list short 'wrong (exn-message e)))])
         (define i (get-item s path (string->number n)))
         (define newest (get-item s path))
         (cond [(not (and (equal? name (item-site i)) (equal? digest (item-digest i)))) (list short 'wrong "it says something else than what was cited")]
               [(= (item-version i) (item-version newest)) (list short 'good "signed, and the newest")]
               [else (list short 'old (format "signed, but version ~a took its place.~a" (item-version newest)
                                              (string-append* (for/list ([v (in-range (add1 (item-version i)) (add1 (item-version newest)))])
                                                                (define c (item-field (get-item s path v) "Correction")) (if c (format " Corrected: ~a" c) "")))))]))])))

(module+ main
  (define pass #f)
  (define-values (folder file) (command-line #:program "check" #:once-each [("--pass-file") f "A file with your pass to the company's shelf" (set! pass (string-trim (file->string f)))] #:args (folder answer) (values folder answer)))
  (define results (check-citations (file->string file) (for/hash ([s (in-hash-values (read-shelves folder pass))]) (values (shelf-name s) (shelf-at s)))))
  (for ([r (in-list results)]) (printf "~a  ~a: ~a\n" (case (second r) [(good) "good "] [(old) "OLD  "] [else "WRONG"]) (first r) (third r)))
  (define (count-of k) (count (lambda (r) (eq? k (second r))) results))
  (printf "~a cited: ~a good, ~a old, ~a wrong\n" (length results) (count-of 'good) (count-of 'old) (count-of 'wrong))
  (when (or (null? results) (positive? (count-of 'wrong))) (exit 1)))
