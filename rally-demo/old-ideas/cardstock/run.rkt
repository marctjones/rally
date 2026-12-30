#lang racket/base
;; Runs a script on a card, and touches nothing outside of the store that it is given. The answer is one of
;;
;;   done     the store afterwards, what to show, where to go and what to save in files
;;   asks     a question for the person: run it again with the answer added to #:answers
;;   wants    a file or an address outside the stack: the person says yes or no, and it is run again with what was read
;;   stopped  what went wrong, and where. Nothing was changed.
;;
;; A script that asks is run again from its start with the answers so far. That gives the same up to the question, since a script has
;; nothing else that it could depend on. So all that a script does is one step, or nothing.
(require racket/contract/base racket/list racket/match racket/string "../base/store.rkt" "../base/formula.rkt" "script.rkt" "model.rkt")
(provide
 (contract-out
  [struct done ([store store?] [says (listof string?)] [go (or/c #f symbol? id/c)] [saves (listof (cons/c string? string?))])]
  [struct asks ([question string?])]
  [struct wants ([kind (or/c 'write 'read 'fetch)] [target string?])]
  [struct stopped ([line exact-positive-integer?] [words string?])]
  [run-script (->* (store? id/c (listof act?) string?) (#:label string? #:answers (listof (cons/c (or/c asks? wants?) (or/c string? #t)))) (or/c done? asks? wants? stopped?))]
  [run-lines (->* (store? id/c string? string?) (#:label string? #:answers list?) (or/c done? asks? wants? stopped?))]
  [file-name-trouble (-> string? (or/c #f string?))]
  [address-host (-> string? (or/c #f string?))]))

(struct done (store says go saves) #:transparent)
(struct asks (question) #:transparent)
(struct wants (kind target) #:transparent)
(struct stopped (line words) #:transparent)

(define longest-text 100000)
(define most-work 100000)

(define (run-lines s card text today #:label [label "Script"] #:answers [answers '()])
  (define r (read-script text 'button))
  (cond [(trouble? r) (stopped (trouble-line r) (trouble-words r))]
        [else (run-script s card (block-acts (first (script-blocks r))) today #:label label #:answers answers)]))

(define (run-script start card acts today #:label [label "Script"] #:answers [answers '()])
  (let/ec return
    ;; what changes while it runs, and is gone when it ends
    (define s start)
    (define made (hash))
    (define left answers)
    (define says '()) (define saves '()) (define go #f) (define newest #f)
    (define work (box most-work))
    (define (stop! a words) (return (stopped (act-line a) words)))
    (define (spend! a n) (set-box! work (- (unbox work) n)) (when (negative? (unbox work)) (stop! a "This is too much work for a script.")))
    ;; the answer to a question that was asked in an earlier run, or the end of this one
    (define (answer-to q) (if (and (pair? left) (equal? q (caar left))) (begin0 (cdar left) (set! left (cdr left))) (return q)))
    (define (value a on f)
      (define v (with-handlers ([too-much? (lambda (_) (stop! a "This is too much work for a script."))]) (how-value (evaluate f (make-lookup s on today #:made made #:work work)))))
      (cond [(problem? v) (stop! a (problem-words v))]
            [(and (string? v) (> (string-length v) longest-text)) (stop! a "The text is too long.")]
            [(and (rational? v) (exact? v) (> (+ (integer-length (numerator v)) (integer-length (denominator v))) 2000)) (stop! a "The number is too large.")]
            [else v]))
    (define (words a on f) (define w (value->words (value a on f))) (if (> (string-length w) longest-text) (stop! a "The text is too long.") w))
    (define (make! name v) (set! made (hash-set (for/hash ([(k old) (in-hash made)] #:unless (string-ci=? k name)) (values k old)) name v)))
    (define (put! a on name v)
      (define f (find-field s on name))
      (unless f (stop! a (format "There is no field called ~a here." name)))
      (define plain (value->plain f v))
      (when (problem? plain) (stop! a (problem-words plain)))
      (spend! a 10)
      (set! s (set-field s on (string->symbol (thing-id f)) plain)))
    ;; into a field of that name, or else a name of the script's own
    (define (keep! a on name v) (if (find-field s on name) (put! a on name v) (make! name v)))
    (define (sort-of a name) (or (find-sort s name) (stop! a (format "There is no kind of card called ~a." name))))
    (define (file! a on f) (define name (words a on f)) (define wrong (file-name-trouble name)) (if wrong (stop! a wrong) name))
    (define (run! acts on) (for ([a (in-list acts)]) (run-one! a on)))
    (define (run-one! a on)
      (spend! a 1)
      (unless (store-thing s on) (stop! a "The card is deleted."))
      (match* ((act-kind a) (act-parts a))
        [('stop _) (finish)]
        [('set (list name f)) (put! a on name (value a on f))]
        [('let (list name f)) (when (find-field s on name) (stop! a (format "~a is a field. It is written: set ~a to a value." name name))) (make! name (value a on f))]
        [('if (list f yes no)) (define v (value a on f)) (cond [(eq? v #t) (run! yes on)] [(memq v '(#f empty)) (run! no on)] [else (stop! a (format "`if` needs yes or no, and this is “~a”." (value->words v)))])]
        [('each (list kind test body))
         (for ([c (in-list (cards-of s (thing-id (sort-of a kind))))] #:when (store-thing s (thing-id c)))
           (spend! a 1)
           (when (or (not test) (eq? #t (value a (thing-id c) test))) (run! body (thing-id c))))]
        [('new (list kind values-of))
         (define given (for/list ([p (in-list values-of)]) (cons (car p) (value a on (cdr p)))))
         (define-values (s* id) (add-thing s 'card (hasheq 'sort (thing-id (sort-of a kind)))))
         (set! s s*) (set! newest id)
         (spend! a 10)
         (for ([p (in-list given)]) (put! a id (car p) (cdr p)))]
        [('delete _) (spend! a 10) (for ([p (in-list (parts-of s on))] #:when (equal? on (thing-field p 'on))) (set! s (remove-entry s (thing-id p)))) (set! s (remove-entry s on))]
        [('go (list (? symbol? where))) (set! go (if (eq? where 'new) (or newest (stop! a "This script has made no new card.")) where))]
        [('go (list f)) (define v (value a on f)) (set! go (or (find-card s v) (stop! a (format "There is no card “~a”." (value->words v)))))]
        [('show (list f)) (set! says (cons (words a on f) says))]
        [('ask (list f name)) (keep! a on name (typed (answer-to (asks (words a on f)))))]
        [('save (list f to)) (define name (file! a on to)) (define text (words a on f)) (answer-to (wants 'write name)) (set! saves (cons (cons name text) (filter (lambda (p) (not (equal? name (car p)))) saves)))]
        [('read (list f name)) (keep! a on name (taken a (answer-to (wants 'read (file! a on f)))))]
        [('fetch (list f name))
         (define to (words a on f))
         (unless (address-host to) (stop! a (format "“~a” is no address that a script can fetch: it begins with https://." to)))
         (keep! a on name (taken a (answer-to (wants 'fetch to))))]))
    (define (taken a t) (if (and (string? t) (<= (string-length t) longest-text)) t (stop! a "The text is too long.")))
    (define (finish)
      (define after (store-change start label (lambda (_) s)))
      (return (done after (reverse says) (if (and (string? go) (not (store-thing s go))) #f go) (reverse saves))))
    (run! acts card)
    (finish)))
;; An answer that is a number is one, so that it can be reckoned with
(define (typed t) (define n (string->number (string-trim t) 10 'read 'decimal-as-exact)) (cond [(and (rational? n) (exact? n)) n] [(string=? "" (string-trim t)) 'empty] [else t]))

;; A script names a file by its name alone, beside the stack, and only a file that no system runs
(define (file-name-trouble name)
  (cond [(not (regexp-match? #px"^(?:\\p{L}|\\p{N})(?:\\p{L}|\\p{N}|[ _.-]){0,80}$" name)) (format "“~a” is no file name that a script can use: letters, numbers, spaces, - and _." name)]
        [(not (regexp-match? #px"(?i:\\.(txt|csv|md))$" name)) "A script can only use files that end in .txt, .csv or .md."]
        [(regexp-match? #px"(?i:^(con|prn|aux|nul|com\\d|lpt\\d)\\.)" name) (format "Windows has no file called ~a." name)]
        [else #f]))
(define (address-host a) (match (regexp-match #px"^https://([a-z0-9.-]+)(?::\\d{1,5})?(?:[/?][^\\s]*)?$" a) [(list _ host) host] [_ #f]))
