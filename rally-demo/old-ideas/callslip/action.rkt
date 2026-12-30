#lang racket/base
;; Acting in two steps. Asking for a plan changes nothing: it gives the exact thing that would be done, as text, with its digest and a
;; token. Only the plan that is kept here can be carried out, once, by whoever has both. Carrying it out again gives the same receipt.
;; So what a person agreed to is what happens, and an agent that is only shown the plan cannot carry it out.
(require racket/contract/base racket/list racket/match racket/random racket/string file/sha1 "item.rkt")
(provide
 (contract-out
  [struct question ([name string?] [kind string?] [words string?])]
  [action-questions (-> item? (listof question?))]
  [struct plan ([text string?] [digest string?] [token string?] [expires exact-integer?])]
  [desk? (-> any/c boolean?)]
  [new-desk (->* ((-> string? string?)) (#:seconds exact-positive-integer?) desk?)]     ; what carries out a plan's text, and says what it did
  [prepare (->* (desk? item? string? (hash/c string? string?)) (#:for (or/c #f string?)) (or/c plan? string?))]        ; the digest of the action that was read. A string: what is wrong
  [commit (-> desk? string? string? (or/c (cons/c 'done string?) (cons/c 'refused string?)))]))
(struct question (name kind words) #:transparent)
(struct plan (text digest token expires))
(struct desk (carry-out seconds plans lock))           ; plans: digest -> (vector plan receipt-or-#f)
(define (new-desk carry-out #:seconds [seconds 600]) (desk carry-out seconds (make-hash) (make-semaphore 1)))
(define most-plans 100)

;; ? name (kind): what is asked
(define (action-questions i)
  (for/list ([l (in-list (string-split (item-body i) "\n"))] #:when (string-prefix? l "? "))
    (match (regexp-match #px"^\\? ([a-z-]+) \\(([^()]+)\\): (.+)$" l)
      [(list _ name kind words) (question name kind words)]
      [_ (raise-user-error 'action "this is no question: ~a" l)])))

(define (prepare d i digest answers #:for [who #f])
  (define questions (action-questions i))
  (define (answer q) (hash-ref answers (question-name q) #f))
  (define extra (remove* (map question-name questions) (hash-keys answers)))
  (cond
    [(not (equal? digest (item-digest i))) "The action is not the one you read. Read it again."]
    [(pair? extra) (format "It does not ask for ~a." (string-join extra ", "))]
    [(findf (lambda (q) (not (answer q))) questions) => (lambda (q) (format "An answer is missing: ~a (~a)" (question-name q) (question-kind q)))]
    [(findf (lambda (q) (not (fits-kind? (question-kind q) (answer q)))) questions) => (lambda (q) (format "This does not fit ~a (~a)." (question-name q) (question-kind q)))]
    [else
     (define expires (+ (current-seconds) (desk-seconds d)))
     (define token (bytes->hex-string (crypto-random-bytes 16)))
     (define text
       (string-append*
        (format "Plan for: ~a~a version ~a\nAction: ~a\n" (item-site i) (item-path i) (item-version i) digest)
        (append (for/list ([n '("Effect" "Goes-to" "Undo")]) (format "~a: ~a\n" n (item-field i n)))
                (if who (list (format "Asked by: ~a\n" who)) '())
                (list (format "Number: ~a\n\n" (bytes->hex-string (crypto-random-bytes 4))))
                (for/list ([q (in-list questions)]) (format "~a: ~a\n" (question-name q) (answer q))))))
     (define p (plan text (digest-of (string->bytes/utf-8 text)) token expires))
     (call-with-semaphore (desk-lock d)
       (lambda ()
         (for ([(k v) (in-hash (hash-copy (desk-plans d)))] #:when (< (plan-expires (vector-ref v 0)) (current-seconds))) (hash-remove! (desk-plans d) k))
         (cond [(>= (hash-count (desk-plans d)) most-plans) "Too many plans are waiting. Try again later."]
               [else (hash-set! (desk-plans d) (plan-digest p) (vector p #f)) p])))]))
;; an answer is one line, and hides nothing
(define (fits-kind? kind s)
  (and (not (string-contains? s "\n")) (equal? s (show-hidden s)) (<= 1 (string-length s) 500)
       (with-handlers ([exn:fail:user? (lambda (_) #f)])
         (record-lines (item #"" '() (format "a (~a): ~a" kind s))) #t)))

(define (same? a b) (and (= (string-length a) (string-length b)) (zero? (for/fold ([d 0]) ([x (in-string a)] [y (in-string b)]) (bitwise-ior d (bitwise-xor (char->integer x) (char->integer y)))))))
(define (commit d digest token)
  (call-with-semaphore (desk-lock d)
    (lambda ()
      (match (hash-ref (desk-plans d) digest #f)
        [(and v (vector p receipt))
         (cond [(not (same? token (plan-token p))) (cons 'refused "The token is not this plan's.")]
               [receipt (cons 'done receipt)]
               [(< (plan-expires p) (current-seconds)) (cons 'refused "The plan is too old. Ask for a new one.")]
               [else (define said ((desk-carry-out d) (plan-text p))) (vector-set! v 1 said) (cons 'done said)])]
        [_ (cons 'refused "There is no such plan.")]))))
