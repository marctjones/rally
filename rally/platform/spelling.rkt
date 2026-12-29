#lang racket/base
;; Spelling (rally #51): the misspelled words of a text, with suggestions, from the system's own
;; checker, so the words a user taught it in other applications count here too; and the words that are there twice.
;; What a word is is the same on every system (private/spelling-words.rkt), and so is what counts as repeated.
;;
;; One interface, a backend per OS (private/spelling-macos.rkt: NSSpellChecker; -windows.rkt: the
;; Spell Checking API, ISpellChecker; -unix.rkt: Enchant 2, usually over Hunspell dictionaries),
;; chosen once on first use, and a test backend over a word list. A backend is a `spelling-backend`:
;; plain procedures. `current-spelling-backend` picks the one in use. Its check is told whether the suggestions are
;; wanted, which on macOS are nearly all of the time a check takes (rally #518); a check that takes no such argument gives them always.
;;
;; Languages are BCP 47 tags with a hyphen ("en-US"); #f means the system's or user's own.
;; Positions are string positions in the text checked, whatever units the system counts in.
(require racket/contract/base racket/list racket/lazy-require
         "private/os.rkt" "private/spelling-words.rkt")

(define misspelling-kind/c (or/c 'misspelled 'repeated))
(provide
 (contract-out
  [misspelling (->i ([start exact-nonnegative-integer?] [end (start) (and/c exact-nonnegative-integer? (>=/c start))]
                     [suggestions (listof string?)])
                    (#:kind [kind misspelling-kind/c])
                    [_ misspelling?])]
  [misspelling? (-> any/c boolean?)]
  [misspelling-start (-> misspelling? exact-nonnegative-integer?)]
  [misspelling-end (-> misspelling? exact-nonnegative-integer?)]
  [misspelling-suggestions (-> misspelling? (listof string?))]
  [misspelling-kind (-> misspelling? misspelling-kind/c)]
  [check-spelling (->* (string?) (#:language (or/c #f string?) #:suggestions? any/c) (listof misspelling?))]
  [spelling-languages (-> (listof string?))]
  [learn-word! (->* (string?) (#:language (or/c #f string?)) void?)]
  [forget-word! (->* (string?) (#:language (or/c #f string?)) void?)]
  [spelling-backend? (-> any/c boolean?)]
  [make-spelling-backend
   (->* (#:name symbol?
         #:check (or/c (procedure-arity-includes/c 2) (procedure-arity-includes/c 3))   ; check-spelling looks at what it answers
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

;; text[start, end) is wrong. kind 'misspelled: suggestions are replacements, best first (possibly none).
;; kind 'repeated: the word is the one before it again, to be taken out; it has no suggestions.
(struct misspelling (start end suggestions kind) #:transparent #:constructor-name misspelling-of #:omit-define-syntaxes)
(define (misspelling start end suggestions #:kind [kind 'misspelled]) (misspelling-of start end suggestions kind))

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

(define (check-spelling text #:language [lang #f] #:suggestions? [suggestions? #t])
  (define check (spelling-backend-check (backend)))
  (define found
    (cond
      [(procedure-arity-includes? check 3) (check text lang (and suggestions? #t))]
      [suggestions? (check text lang)]
      [else (for/list ([m (in-list (check text lang))]) (misspelling (misspelling-start m) (misspelling-end m) '() #:kind (misspelling-kind m)))]))
  (unless (and (list? found) (andmap misspelling? found)) (raise-result-error 'check-spelling "(listof misspelling?)" found))
  (for ([m (in-list found)])
    (unless (<= (misspelling-end m) (string-length text))
      (raise-result-error 'check-spelling "misspellings inside the text" found)))
  ;; one of the two that is misspelled is said to be that alone
  (define (found-there? from to) (for/or ([m (in-list found)]) (and (< (misspelling-start m) to) (< from (misspelling-end m)))))
  (define repeated
    (for/list ([sp (in-list (repeated-spans text))] #:unless (found-there? (car sp) (cdr sp)))
      (misspelling (car sp) (cdr sp) '() #:kind 'repeated)))
  (sort (append found repeated) < #:key misspelling-start))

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
   #:check (lambda (text lang suggestions?)
             (for*/list ([sp (in-list (word-spans text))]
                         [w (in-value (plain-apostrophes (substring text (car sp) (cdr sp))))]
                         #:unless (hash-ref known (string-downcase w) #f))
               (misspelling (car sp) (cdr sp) (if suggestions? (suggest w) '()))))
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
  (check-equal? (misspelling-kind (misspelling 0 3 '("the"))) 'misspelled))
