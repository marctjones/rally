#lang racket/base
;; A script: some runs of commands (command-run.rkt) that can be done again, as one value (layer 1). It is made afterwards, from what was done, or read from
;; data that somebody else wrote, as an assistant that proposes something. Both are the same: a list of commands with what each is given.
;;
;;   (steps->script "Close and hand over" steps)   from steps that were done, in the order in which they were
;;   (script-ask s 'matter #t)                     what is asked when it is run, and what stays as it was
;;   (script-run s commands place #:with (hasheq 'matter 3) #:work state)
;;   (script->data s)  (data->script d)            as JSON has it
;;   (commands->data commands)                     what somebody who writes such data has to know of the commands
;;
;; What a step is given is one of three: data, a part of the script, or what an earlier step gave. A part is a thing or a value that is named once: the
;; same thing in several steps is one part. It has its value, and says whether that is asked for instead. A thing that an earlier step gave is known by its
;; key, so the step is linked to that one by itself: a new matter gets another number each time.
;;
;; A script runs as one step of the work it is given, under the name of who asked for it. When a step can't be done, the work is put back as it was. What a
;; command did elsewhere, such as a letter that is sent, no program can take back, and the answer says so.
(require racket/list racket/match racket/string "../base/words.rkt" "action.rkt" "command.rkt" "command-data.rkt" "command-run.rkt" "kind.rkt" "request.rkt" "signal.rkt" "work.rkt")
(provide (struct-out script) (struct-out part) (struct-out step) (struct-out from-part) (struct-out from-step)
         steps->script script-ask script-problems script-id script-run script->data data->script commands->data work-done command-called)

(struct script (name parts steps)
  #:property prop:custom-write (lambda (s out _mode) (fprintf out "#<script ~s>" (script-name s))))
(struct part (name prompt kind value shown ask?) #:transparent)      ; as a `use`, and whether it is asked for
(struct step (command title with problem) #:transparent)             ; with: a hash, input -> data, a from-part or a from-step. problem: as a done's
(struct from-part (name) #:transparent)
(struct from-step (index) #:transparent)                             ; counted from 0

;; ---- what was done ------------------------------------------------------------------------------------

;; The steps of a work, and the runs in the log that made none of them, the newest first. A run whose step was taken back is not among them.
(define (work-done w log-runs)
  (define ever (for/hasheqv ([r (in-list (if w (work-runs-ever w) '()))]) (values (done-number r) #t)))
  (define of-steps
    (append* (for/list ([s (in-list (if w (work-steps w) '()))])
               (if (null? (work-step-runs s))
                   (list (done (work-step-number s) #f (work-step-label s) '() '() (work-step-author s) (work-step-time s) 'by-hand #f))
                   ;; the work knows whose it is, where a program says so itself
                   (for/list ([r (in-list (work-step-runs s))]) (if (equal? (done-author r) (work-step-author s)) r (struct-copy done r [author (work-step-author s)])))))))
  (sort (remove-duplicates (append of-steps (filter (lambda (r) (not (hash-has-key? ever (done-number r)))) log-runs)) eqv? #:key done-number) > #:key done-number))

(define (steps->script name dones)
  (define-values (parts steps _gave)
    (for/fold ([parts '()] [steps '()] [gave '()]) ([d (in-list (sort dones < #:key done-number))] [at (in-naturals)])
      (define-values (more with)
        (for/fold ([parts parts] [with (hasheq)]) ([u (in-list (done-uses d))])
          (define thing (and (use-kind u) (cons (use-kind u) (use-value u))))
          (cond
            [(and thing (assoc thing gave)) => (lambda (g) (values parts (hash-set with (use-name u) (from-step (cdr g)))))]
            [(and thing (findf (lambda (p) (equal? thing (cons (part-kind p) (part-value p)))) parts))
             => (lambda (p) (values parts (hash-set with (use-name u) (from-part (part-name p)))))]
            [else
             (define name (unused (use-name u) (map part-name parts)))
             (values (append parts (list (part name (use-prompt u) (use-kind u) (use-value u) (use-shown u) #f)))
                     (hash-set with (use-name u) (from-part name)))])))
      (values more (cons (step (done-command d) (done-title d) with (done-problem d)) steps)
              ;; of a list nobody can say which one was meant
              (if (= 1 (length (done-gave d))) (cons (cons (first (done-gave d)) at) gave) gave))))
  (script name parts (reverse steps)))
(define (unused name taken)
  (for/first ([n (in-naturals 1)] #:do [(define s (if (= n 1) name (string->symbol (format "~a-~a" name n))))] #:unless (memq s taken)) s))

(define (script-ask s name ask?)
  (unless (memq name (map part-name (script-parts s))) (raise-arguments-error 'script-ask "the script has no such part" "part" name "script" s))
  (struct-copy script s [parts (for/list ([p (in-list (script-parts s))]) (if (eq? name (part-name p)) (struct-copy part p [ask? ask?]) p))]))

;; Its name as one word, for a command and for the prompt
(define (script-id s)
  (define word (string-trim (regexp-replace* #px"(?:(?!\\p{L}|\\p{N}).)+" (string-downcase (script-name s)) "-") "-"))
  (string->symbol (if (regexp-match? #px"^\\p{L}" word) word (string-append "script" (if (string=? word "") "" "-") word))))

;; ---- running ------------------------------------------------------------------------------------------

(define (command-called commands id) (findf (lambda (c) (eq? id (command-id c))) commands))
(define (title-of commands st)
  (define c (command-called commands (step-command st)))
  (cond [(step-title st)] [c (plain-title (command-title c))] [else (symbol->string (step-command st))]))

;; Why it can't be run with these commands, whatever it is given: for each such step (cons index words)
(define (script-problems s commands)
  (for*/list ([(st i) (in-indexed (script-steps s))]
              [why (in-value (case (step-problem st)
                               [(by-hand) (word 'script-by-hand)]
                               [(no-key) (word 'script-no-key)]
                               [(kept-out) (word 'script-kept-out)]
                               [else (and (not (command-called commands (step-command st))) (word 'script-no-command))]))]
              #:when why)
    (cons i (word 'script-step-off (add1 i) (title-of commands st) why))))

;; What the last command gave, or an off-because when it was not done. with: a value for each part that is asked for, and for others that are to be different.
;; state: the signal of a work, or #f. Raises exn:fail:command-input for what is wrong with `with`, and what a command raises.
(define (script-run s commands place #:with [with (hasheq)] #:work [state #f] #:author [author (current-author)])
  (check-given s with)
  (define (value-of p) (hash-ref with (part-name p) (lambda () (part-value p))))
  (define values-of-parts (for/hasheq ([p (in-list (script-parts s))]) (values (part-name p) (value-of p))))
  (define before (and state (signal-peek state)))
  (define (one st given-by)
    (define c (command-called commands (step-command st)))
    (define h (for/hasheq ([(k v) (in-hash (step-with st))])
                (values k (match v
                            [(from-part name) (hash-ref values-of-parts name)]
                            [(from-step i) (or (key-given (list-ref (script-steps s) i) commands (list-ref (reverse given-by) i)) (word-raise 'script-gave-nothing (add1 i)))]
                            [_ v]))))
    (command-run-with c place h))
  ;; -> what the last one gave, how many were done, and why the next one wasn't, or what it raised
  (define (go)
    (let loop ([steps (script-steps s)] [given-by '()])
      (cond
        [(null? steps) (list (if (null? given-by) (void) (first given-by)) (length given-by) #f)]
        [else
         (define said (with-handlers ([exn:fail:command-input? (lambda (e) (off-because (exn-message e)))] [exn:fail? (lambda (e) (failure e))]) (one (first steps) given-by)))
         (if (or (off-because? said) (failure? said)) (list #f (length given-by) said) (loop (rest steps) (cons said given-by)))])))
  (define problems (script-problems s commands))
  (cond
    [(pair? problems) (off-because (cdr (first problems)))]
    [(memq s running) (off-because (word 'script-in-itself))]
    [else
     (define-values (result runs)
       (while-running s (lambda () (as-asked-by author (lambda () (if (current-runs) (values (go) (current-runs)) (call-gathering-runs go)))))))
     (match-define (list gave n wrong) result)
     (define after (and state (signal-peek state)))
     (define (heard! runs) (unless (current-runs) (call-at place (lambda () (for-each run-over! runs)))))
     (cond
       [(not wrong)
        (when (and state (not (eq? before after)))
          (signal-set! state (call-as-runs runs (lambda () (work-change (work-pause before) (script-name s) (lambda (_) (work-value after)) #:author author)))))
        (heard! runs)
        gave]
       [else
        (when (and state (not (eq? before after))) (signal-set! state before))
        ;; what the ones before it did, and that is not taken back with the work
        (define stay (if state (let ([ever (work-runs-ever after)]) (filter (lambda (r) (not (memq r ever))) runs)) runs))
        (heard! stay)
        (when (failure? wrong) (raise (failure-exn wrong)))
        (define st (list-ref (script-steps s) n))
        (off-because (string-join (append (list (word 'script-step-off (add1 n) (title-of commands st) (full-stop (off-because-why wrong))))
                                          (cond [(zero? n) '()]
                                                [(not state) (list (word 'script-stays-done))]
                                                [(null? stay) (list (word 'script-taken-back))]
                                                [(current-runs) (list (word 'script-work-taken-back))]
                                                [else (list (word 'script-taken-back-but (string-join (remove-duplicates (map done-title stay)) ", ")))]))
                                  " ")
                     #:offer (off-because-offer wrong))])]))
(struct failure (exn))
;; The scripts at work now, each run by the one behind it. One that comes to run itself, through a command that was made of another script, would never end
(define running '())
(define (while-running s thunk)
  (define was running)
  (dynamic-wind (lambda () (set! running (cons s was))) thunk (lambda () (set! running was))))
;; A work takes anything as an author, as a program that has names for people does; a request only its own
(define (as-asked-by author thunk) (if (or (eq? author 'person) (author? author)) (call-as-author author thunk) (thunk)))
(define (full-stop s) (if (regexp-match? #rx"[.?!]$" s) s (string-append s ".")))
(define (word-raise . vs) (raise (exn:fail:command-input (apply word vs) (current-continuation-marks))))
;; The key of the thing that a step gave, or #f when it gave none
(define (key-given st commands v)
  (define k (command-gives (command-called commands (step-command st))))
  (define one (if (and (pair? v) (null? (cdr v))) (car v) v))
  (and k (kind-keyed? k) (kind-of? k one) (kind-key k one)))
(define (check-given s with)
  (for ([k (in-list (sort (hash-keys with) symbol<?))] #:unless (memq k (map part-name (script-parts s)))) (word-raise 'script-no-part (symbol->string k)))
  (for ([p (in-list (script-parts s))] #:when (part-ask? p) #:unless (hash-has-key? with (part-name p))) (word-raise 'script-part-missing (symbol->string (part-name p)))))

;; ---- as data ------------------------------------------------------------------------------------------

;; What JSON has no form for is an object that says what it is: {"symbol": "x"}, {"number": "1/3"}, {"part": "matter"}, {"step": 1}, counted from 1
(define (value->json v)
  (match v
    [(from-part name) (hasheq 'part (symbol->string name))]
    [(from-step i) (hasheq 'step (add1 i))]
    [(? symbol?) (hasheq 'symbol (symbol->string v))]
    [(? list?) (map value->json v)]
    [(or (? string?) (? boolean?) (? exact-integer?) (? flonum?)) v]
    [_ (hasheq 'number (number->string v))]))
(define (script->data s)
  (hasheq 'name (script-name s)
          'parts (for/list ([p (in-list (script-parts s))])
                   (define h (hasheq 'name (symbol->string (part-name p)) 'prompt (part-prompt p) 'value (value->json (part-value p)) 'shown (part-shown p) 'ask (part-ask? p)))
                   (if (part-kind p) (hash-set h 'kind (symbol->string (part-kind p))) h))
          'steps (for/list ([st (in-list (script-steps s))])
                   (define h (if (step-title st) (hasheq 'title (step-title st)) (hasheq)))
                   (cond [(step-problem st) => (lambda (p) (hash-set (if (step-command st) (hash-set h 'command (symbol->string (step-command st))) h) 'problem (symbol->string p)))]
                         [else (hash-set* h 'command (symbol->string (step-command st))
                                          'with (for/hasheq ([(k v) (in-hash (step-with st))]) (values k (value->json v))))]))))

(define most-steps 1000)
(define (wrong . vs) (raise (exn:fail:command-input (apply format vs) (current-continuation-marks))))
;; It can come from anywhere, so everything in it is looked at. What is left out: the parts, a title, and what a step is given when that is nothing
(define (data->script d)
  (define (field h k ok? what where [none (lambda () (wrong "~a: ~a is missing" where k))])
    (define v (hash-ref h k none))
    (cond [(or (not (hash-has-key? h k)) (ok? v)) v] [else (wrong "~a: ~a is to be ~a" where k what)]))
  (define (table! v where) (unless (hash? v) (wrong "~a is to be an object" where)))
  (define (json->value v where)
    (match v
      [(or (? string?) (? boolean?) (? rational?)) v]
      [(? list?) (map (lambda (x) (json->value x where)) v)]
      [(hash-table ('symbol (? string? s))) (string->symbol s)]
      [(hash-table ('number (? string? s))) (or (and (regexp-match? #px"^-?[0-9]{1,300}/[0-9]{1,300}$" s) (string->number s 10)) (wrong "~a: ~s is no number" where s))]
      [_ (wrong "~a: it is not what a command is given" where)]))
  (table! d "the script")
  (define parts
    (for/list ([p (in-list (field d 'parts list? "a list" "the script" '()))] [i (in-naturals 1)])
      (define where (format "part ~a" i))
      (table! p where)
      (define name (string->symbol (field p 'name string? "a text" where)))
      (define kind (field p 'kind string? "a text" where #f))
      (define value (json->value (field p 'value (lambda (_) #t) "" where) where))
      (part name (field p 'prompt string? "a text" where "") (and kind (string->symbol kind)) value
            (field p 'shown string? "a text" where (lambda () (format "~a" value))) (field p 'ask boolean? "true or false" where #f))))
  (define names (map part-name parts))
  (let ([twice (check-duplicates names)]) (when twice (wrong "two parts are called ~a" twice)))
  (define steps (field d 'steps list? "a list" "the script"))
  (when (null? steps) (wrong "there is nothing to do"))
  (when (> (length steps) most-steps) (wrong "these are more than ~a steps" most-steps))
  (script (field d 'name string? "a text" "the script") parts
          (for/list ([st (in-list steps)] [i (in-naturals)])
            (define where (format "step ~a" (add1 i)))
            (table! st where)
            (define title (field st 'title string? "a text" where #f))
            (define problem (field st 'problem (lambda (v) (member v '("by-hand" "no-key" "kept-out"))) "by-hand, no-key or kept-out" where #f))
            (define command (field st 'command string? "a text" where (lambda () (if (and problem title) #f (wrong "~a: command is missing" where)))))
            (define with (field st 'with hash? "an object" where (hasheq)))
            (step (and command (string->symbol command)) title
                  (for/hasheq ([(k v) (in-hash with)])
                    (values k
                            (match v
                              [(hash-table ('part (? string? s))) (if (memq (string->symbol s) names) (from-part (string->symbol s)) (wrong "~a: there is no part ~a" where s))]
                              [(hash-table ('step n)) (if (and (exact-integer? n) (<= 1 n i)) (from-step (sub1 n)) (wrong "~a: it can only take what an earlier step gave" where))]
                              [_ (json->value v where)])))
                  (and problem (string->symbol problem))))))

;; For each command: its id, title and help, and a schema of what it is given
(define (commands->data commands)
  (for/list ([c (in-list commands)])
    (hasheq 'command (symbol->string (command-id c)) 'title (plain-title (command-title c)) 'help (command-help c) 'with (command-schema c))))
