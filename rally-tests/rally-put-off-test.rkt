#lang racket/base
;; Racket's full collection does not come while somebody types (rally #712, #733; base/put-off.rkt, host/native/driver/work.rkt).
(require rackunit (only-in racket/list first second) "collector-runs.rkt")
(module+ test
  (when (eq? (system-type 'vm) 'chez-scheme)
    (define rally `(dynamic-require (string->path ,(path->string main)) #f))
    (define (from name) `(dynamic-require (string->path ,(path->string main)) ',name))
    ;; what is kept grows memory for good, by some 100 MB until Racket collects everything of its own accord, where 150 are in use
    (define count-full '(begin (define full (make-log-receiver (current-logger) 'debug 'GC))
                               (define (count!) (let loop ([n 0]) (define v (sync/timeout 0 full)) (cond [(not v) n] [(regexp-match? #rx"MAJ" (vector-ref v 1)) (loop (add1 n))] [else (loop n)])))
                               (define kept '())
                               (define start (current-memory-use))
                               (define limit (* 8192 (sqrt start)))
                               ;; until memory has grown by so much of what Racket lets it
                               (define (grow! part) (let loop () (when (< (- (current-memory-use) start) (* part limit)) (set! kept (cons (make-bytes 1000000 1) kept)) (loop))))))
    (define (of-put-off name) `(dynamic-require (string->path ,(path->string put-off)) ',name))
    (test-case "while somebody is at the program a full collection is put off, up to a bound (#712)"
      (define begin-it `((dynamic-require (string->path ,(path->string memory)) 'give-back-memory!)))
      (define (at-it? yes?) `(,(of-put-off 'put-off-until!) ,(if yes? '(+ (current-inexact-milliseconds) 1e6) 0.0)))
      (define is `(,(of-put-off 'full-collection-is)))
      (define (said . program) (void (apply tried `(,rally ,begin-it ,count-full ,@program))))
      (said (at-it? #t) `(unless (eq? ,is 'far) (error "not far at first"))
            '(grow! 0.8) `(let ([is ,is]) (unless (memq is '(near due)) (error "not near" is)))      ; what is held grows a little faster
            '(grow! 1.5) `(unless (eq? ,is 'due) (error "not due"))
            '(define n (count!)) '(unless (zero? n) (error "collected while somebody typed" n))
            '(grow! 3.3) '(define m (count!)) '(unless (= m 1) (error "not once at the bound" m))
            `(unless (eq? ,is 'far) (error "not far after it")))
      (said (at-it? #f) '(grow! 1.2) '(define n (count!)) '(unless (= n 1) (error "Racket did not collect everything when nobody typed" n)))
      ;; what the program asks for itself it gets
      (said (at-it? #t) '(grow! 1.2) '(collect-garbage) '(define n (count!)) '(unless (= n 1) (error "collect-garbage was put off" n))))
    (test-case "somebody who types at once, before any pause, has no full collection either (#733)"
      (define end-start `((dynamic-require (string->path ,(path->string collector)) 'end-start!)))
      (define (said . program) (void (apply tried `(,rally ,@program))))
      (define at-it `(,(of-put-off 'put-off-until!) (+ (current-inexact-milliseconds) 1e6)))
      (define none '(let ([n (count!)]) (unless (zero? n) (error "collected while somebody typed" n))))
      ;; the start is over before the first input, or after it
      ;; what came before the first input does not count: Racket may collect everything while put-off.rkt is found
      (said end-start count-full at-it '(void (count!)) '(grow! 1.5) none)
      (said count-full at-it '(void (count!)) end-start '(grow! 1.5) none)
      ;; without somebody there Racket collects everything then
      (said end-start count-full '(grow! 1.5) '(when (zero? (count!)) (error "Racket did not collect everything"))))
    (test-case "what is held does not grow while somebody types, though each large thing takes a new block (#733)"
      (define (grown . before)
        (car (apply tried `(,rally ,@before ,count-full
                    (,(of-put-off 'put-off-until!) (+ (current-inexact-milliseconds) 1e6))
                    (void (count!))                                  ; before the first input Racket may
                    (define at-first (now 'current-memory-bytes))
                    (define recent (make-vector 60000 #f))
                    (define at 0)
                    (define most 0)
                    (define half 0)
                    (for ([i 300])
                      (when (= i 150) (set! half most))
                      (void (make-vector 2000000 0))
                      (for ([_ 40000]) (vector-set! recent at (make-bytes 300)) (set! at (modulo (add1 at) 60000)))
                      (set! most (max most (now 'current-memory-bytes))))
                    (let ([n (count!)]) (unless (zero? n) (error "collected while somebody typed" n)))
                    (writeln (list (list (quotient (- half at-first) 1000000) (quotient (- most half) 1000000))))))))
      ;; after a full collection, and before the first
      (for ([before (list `((dynamic-require (string->path ,(path->string memory)) 'give-back-memory!))
                          `((dynamic-require (string->path ,(path->string collector)) 'end-start!)))])
        ;; Where the system puts the blocks decides how many are held at once, 60 to 300 MB of them; what counts is that these stay as many
        (define-values (first-half then) (apply values (grown before)))
        (define said (format "~a MB more, then ~a" first-half then))
        (check-true (< (+ first-half then) 600) said)
        ;; on Windows a block has room for one small thing beside the large one, which keeps some 2 in 100 blocks
        (unless (eq? (system-type) 'windows) (check-true (< then 100) said))))
    ;; Not by Racket's log: what put-off.rkt collects itself isn't in it. Every letter is timed, against a full collection on the same machine
    (define a-document '(define document '()))
    (define (open-it! pairs) `(set! document (for/fold ([v '()]) ([i ,pairs]) (when (= 0 (modulo i 50)) (make-vector 30 i)) (cons (cons i (number->string i)) v))))
    (test-case "whoever types into something large that was just opened waits for no large collection (#745)"
      (for ([pairs '(1200000 3000000)])
        (tried rally `((dynamic-require (string->path ,(path->string memory)) 'give-back-memory!)) a-document
               `(define (input! typed?) (,(of-put-off 'put-off-until!) (+ (current-inexact-milliseconds) 1e6) typed?))
               '(define recent (make-vector 3000 #f))
               '(define (clock) (current-inexact-monotonic-milliseconds))
               '(define (letter! i)
                  (define from (clock))
                  (input! #t)
                  (for ([j 400]) (vector-set! recent (modulo (+ j (* i 400)) 3000) (make-vector 100 j)))
                  (for ([j 1500]) (make-vector 250 j))
                  (- (clock) from))
               '(input! #f) (open-it! pairs)
               '(define times (for/list ([i 1000]) (letter! i)))
               '(define grown (current-memory-use))
               '(for ([i 1000]) (letter! i))
               '(define more (- (current-memory-use) grown))
               '(define full (let ([from (clock)]) (collect-garbage) (- (clock) from)))
               '(void (length document))
               ;; the third longest: another program may hold up the machine once
               '(define long (caddr (sort times >)))
               '(unless (< long (* 0.4 full)) (error "a letter waited" long full))
               '(unless (< more 100000000) (error "what is in use grows" more)))))
    (test-case "garbage does not pile up while somebody types on and the program makes something large now and then, as a copy of unsaved work (#745)"
      (tried rally `((dynamic-require (string->path ,(path->string memory)) 'give-back-memory!)) a-document (open-it! 1200000)
             `((dynamic-require (string->path ,(path->string memory)) 'give-back-memory!)) count-full
             `(define (input!) (,(of-put-off 'put-off-until!) (+ (current-inexact-milliseconds) 1e6) #t))
             '(define at-first (current-memory-use))
             '(define most 0)
             '(define copy #f)
             '(void (count!))
             '(for ([i 1600])
                (input!)
                (when (= 0 (modulo i 100)) (set! copy (for/list ([j 500000]) (cons j j))))
                (for ([j 1000]) (make-vector 100 j))
                (set! most (max most (current-memory-use))))
             '(let ([n (count!)]) (unless (zero? n) (error "collected while somebody typed" n)))
             ;; the copy is some 20 MB, and 16 of them and what the letters leave are 1,600; without the correction 270 pile up, with it 130
             '(unless (< (- most at-first) 200000000) (error "garbage piled up" (- most at-first)))
             '(void (length document) (length copy))))
    (test-case "what opening something large leaves is collected as soon as the program rests, unless somebody types (#745)"
      (define open `(,(from 'open-window) (,(from 'text) "Hello") #:width 200 #:height 100))
      (define (of file name) `(dynamic-require (string->path ,(path->string file)) ',name))
      (define (collected-after typed?)
        (car (apply tried `(,rally ((dynamic-require (string->path ,(path->string window)) 'current-host-loop) 'own) (void ,open)
                 (let wait ([n 300]) (unless (or (zero? n) (< (now 'heap-reserve-ratio) 1)) (sleep 0.1) (wait (sub1 n))))
                 (sleep 2.5) ,count-full ,a-document
                 (define (input! typed?) (,(of work 'note-last-input!) (car (,(of work 'all-works))) typed?))
                 (,(from 'call-soon) (lambda () (input! #f))) (sleep 0.1)
                 (void (count!))
                 ;; all in one callback, so that nothing depends on when this thread has its turn; not so much, and put off for so long, that Racket collects nothing by itself in the middle of it, or little would be left
                 (,(from 'call-soon) (lambda () (,(of-put-off 'put-off-until!) (+ (current-inexact-milliseconds) 60000)) ,(open-it! 1500000) (when ,typed? (input! #t))))
                 (let wait () (when (null? document) (sleep 0.05) (wait)))
                 (define takes (,(of memory 'full-collection-takes)))
                 (define from (current-inexact-milliseconds))
                 (define (after) (- (current-inexact-milliseconds) from))
                 ;; who types makes the program allocate something all the time; without that it rests
                 (let wait () (when (and (zero? (count!)) (< (after) ,(if typed? 4000 7500))) (when ,typed? (void (make-vector 100000 0))) (sleep 0.05) (wait)))
                 (writeln (list (list (after) (max 1000 (* 20 takes) (/ (* takes takes) 5)))))
                 (void (length document))))))
      ;; the first after a second, and on a busy machine some more; the other after the long pause, or not within the 4 s that are looked at
      (define soon (collected-after #f))
      (check-true (< (first soon) 7500) (format "~a" soon))
      (define late (collected-after #t))
      (check-true (>= (first late) (min 4000 (* 0.7 (second late)))) (format "~a" late)))
    (test-case "the pause before a full collection is as much longer as the collection is (#733)"
      (define open `(,(from 'open-window) (,(from 'text) "Hello") #:width 200 #:height 100))
      (define (of file name) `(dynamic-require (string->path ,(path->string file)) ',name))
      (tried rally `((dynamic-require (string->path ,(path->string window)) 'current-host-loop) 'own) `(void ,open)
             '(let wait ([n 300]) (unless (or (zero? n) (< (now 'heap-reserve-ratio) 1)) (sleep 0.1) (wait (sub1 n))))
             '(define many (for/list ([i 6000000]) (cons i i)))      ; slow to go over, unlike large things
             `(,(of memory 'give-back-memory!)) '(sleep 0.5) count-full
             `(define takes (,(of memory 'full-collection-takes)))
             `(define (input!) (,(from 'call-soon) (lambda () (,(of work 'note-last-input!) (car (,(of work 'all-works))) #t))))
             '(input!) '(sleep 0.1) '(grow! 1.2) '(input!)
             '(define from (current-inexact-milliseconds))
             '(let wait ([i 1200]) (cond [(positive? (count!)) (void)] [(zero? i) (error "not collected in a pause")] [else (sleep 0.05) (wait (sub1 i))]))
             '(define after (- (current-inexact-milliseconds) from))
             '(unless (> after (min 25000 (max (* 15 takes) (/ (* takes takes) 7)))) (error "too soon" after takes))
             '(void (length many))))
    (test-case "what was put off is collected in the next pause (#712)"
      (define open `(,(from 'open-window) (,(from 'text) "Hello") #:width 200 #:height 100))
      (tried rally `((dynamic-require (string->path ,(path->string window)) 'current-host-loop) 'own) `(void ,open)
             '(let wait ([n 300]) (unless (or (zero? n) (< (now 'heap-reserve-ratio) 1)) (sleep 0.1) (wait (sub1 n))))
             '(sleep 0.5) count-full
             `(define (input!) (,(from 'call-soon) (lambda () ((dynamic-require (string->path ,(path->string work)) 'note-last-input!) (car ((dynamic-require (string->path ,(path->string work)) 'all-works)))))))
             '(input!) '(sleep 0.1)
             '(for ([i 25]) (input!) (grow! (* 0.05 (add1 i))) (sleep 0.08))
             '(define n (count!)) '(unless (zero? n) (error "collected while somebody typed" n))
             '(let wait ([i 900]) (define m (count!)) (cond [(positive? m) (void)] [(zero? i) (error "not collected in a pause")] [else (sleep 0.05) (wait (sub1 i))]))))))
