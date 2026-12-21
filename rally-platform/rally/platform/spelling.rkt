#lang racket/base
;; Spelling (rally #51): the misspelled words of a text, with suggestions, from the system's own
;; checker, so the words a user taught it in other applications count here too.
;;
;; One interface, a backend per OS (private/spelling-macos.rkt: NSSpellChecker; -windows.rkt: the
;; Spell Checking API, ISpellChecker; -unix.rkt: Enchant 2, usually over Hunspell dictionaries),
;; chosen once on first use, and a test backend over a word list. A backend is a `spelling-backend`:
;; plain procedures. `current-spelling-backend` picks the one in use.
;;
;; Languages are BCP 47 tags with a hyphen ("en-US"); #f means the system's or user's own.
;; Positions are string positions in the text checked, whatever units the system counts in.
(require racket/contract/base racket/list racket/lazy-require
         "private/os.rkt" "private/spelling-words.rkt")

(provide
 (struct-out misspelling)
 (contract-out
  [check-spelling (->* (string?) (#:language (or/c #f string?)) (listof misspelling?))]
  [spelling-languages (-> (listof string?))]
  [learn-word! (->* (string?) (#:language (or/c #f string?)) void?)]
  [forget-word! (->* (string?) (#:language (or/c #f string?)) void?)]
  [spelling-backend? (-> any/c boolean?)]
  [make-spelling-backend
   (->* (#:name symbol?
         #:check (-> string? (or/c #f string?) (listof misspelling?))
         #:languages (-> (listof string?))
         #:learn! (-> string? (or/c #f string?) any)
         #:forget! (-> string? (or/c #f string?) any))
        spelling-backend?)]
  [spelling-backend-name (-> spelling-backend? symbol?)]
  [current-spelling-backend (parameter/c (or/c #f spelling-backend?))]
  [system-spelling-backend (-> spelling-backend?)]
  [make-test-spelling-backend (->* ((listof string?)) (#:languages (listof string?)) spelling-backend?)]))

(lazy-require ["private/spelling-macos.rkt" (macos-spelling-backend)]
              ["private/spelling-windows.rkt" (windows-spelling-backend)]
              ["private/spelling-unix.rkt" (unix-spelling-backend)])

;; ---- data -----------------------------------------------------------------------------------

;; text[start, end) is misspelled; suggestions are replacements, best first (possibly none).
(struct misspelling (start end suggestions) #:transparent
  #:guard (lambda (start end suggestions name)
            (unless (exact-nonnegative-integer? start) (raise-argument-error name "exact-nonnegative-integer?" start))
            (unless (and (exact-nonnegative-integer? end) (<= start end))
              (raise-argument-error name "an end not before start" end))
            (unless (and (list? suggestions) (andmap string? suggestions))
              (raise-argument-error name "(listof string?)" suggestions))
            (values start end suggestions)))

(struct spelling-backend (name check languages learn! forget!))

(define (make-spelling-backend #:name name #:check check #:languages languages
                               #:learn! learn #:forget! forget)
  (spelling-backend name check languages learn forget))

(define system-backend #f)
(define (system-spelling-backend)
  ;; chosen once: the OS does not change under a running program
  (unless system-backend
    (set! system-backend
          (case (platform-os)
            [(macos) (macos-spelling-backend)]
            [(windows) (windows-spelling-backend)]
            [else (unix-spelling-backend)])))
  system-backend)

;; #f means the system's backend, loaded on first use, so loading this module loads no OS backend
(define current-spelling-backend (make-parameter #f))
(define (backend) (or (current-spelling-backend) (system-spelling-backend)))

;; ---- the service ----------------------------------------------------------------------------

(define (check-spelling text #:language [lang #f])
  (define found ((spelling-backend-check (backend)) text lang))
  (for ([m (in-list found)])
    (unless (<= (misspelling-end m) (string-length text))
      (raise-result-error 'check-spelling "misspellings inside the text" found)))
  (sort found < #:key misspelling-start))

(define (spelling-languages)
  (sort (remove-duplicates ((spelling-backend-languages (backend)))) string<?))

(define (learn-word! word #:language [lang #f])
  ((spelling-backend-learn! (backend)) word lang)
  (void))

(define (forget-word! word #:language [lang #f])
  ((spelling-backend-forget! (backend)) word lang)
  (void))

;; ---- the test backend -----------------------------------------------------------------------

;; Words are matched without regard to case; suggestions are the list's words within two edits,
;; nearest first.
(define (make-test-spelling-backend words #:languages [languages '("en-US")])
  (define known (make-hash (for/list ([w (in-list words)]) (cons (string-downcase w) #t))))
  (define (suggest w)
    (define lw (string-downcase w))
    (define scored
      (for*/list ([k (in-list (sort (hash-keys known) string<?))]
                  [d (in-value (edit-distance lw k))]
                  #:when (<= d 2))
        (cons d k)))
    (map cdr (sort scored < #:key car)))
  (make-spelling-backend
   #:name 'test
   #:check (lambda (text lang)
             (for*/list ([sp (in-list (word-spans text))]
                         [w (in-value (plain-apostrophes (substring text (car sp) (cdr sp))))]
                         #:unless (hash-ref known (string-downcase w) #f))
               (misspelling (car sp) (cdr sp) (suggest w))))
   #:languages (lambda () languages)
   #:learn! (lambda (w lang) (hash-set! known (string-downcase w) #t))
   #:forget! (lambda (w lang) (hash-remove! known (string-downcase w)))))

;; Levenshtein distance, one row at a time.
(define (edit-distance a b)
  (define n (string-length b))
  (define last-row
    (for/fold ([prev (build-list (add1 n) values)]) ([ca (in-string a)] [i (in-naturals 1)])
      (reverse
       (for/fold ([row (list i)]) ([cb (in-string b)] [j (in-naturals 1)])
         (cons (min (add1 (list-ref prev j))
                    (add1 (car row))
                    (+ (list-ref prev (sub1 j)) (if (char=? ca cb) 0 1)))
               row)))))
  (last last-row))

(module+ test
  (require rackunit)
  (check-equal? (edit-distance "teh" "the") 2)
  (check-equal? (edit-distance "kitten" "sitting") 3)
  (check-equal? (edit-distance "" "ab") 2)
  (check-exn exn:fail:contract? (lambda () (misspelling 3 1 '()))))
