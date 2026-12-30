#lang racket/base
;; When Racket's collector works in a program with windows (rally #431, #450, #676, #681, #685, #712; base/start-collector.rkt, base/memory.rkt, base/put-off.rkt): on what is new alone while it
;; starts; on everything once when its first window has been left alone; and again when enough has been allocated since to be worth it. In processes of their own, as
;; each start happens once in one.
(require rackunit racket/port racket/runtime-path racket/system compiler/find-exe)
(define-runtime-path here "rally-memory-test.rkt")
(define-runtime-path main "../rally/main.rkt")
(define-runtime-path startup "../rally/startup.rkt")
(define-runtime-path window "../rally/private/windows/window.rkt")
(define-runtime-path memory "../rally/private/base/memory.rkt")
(define-runtime-path put-off "../rally/private/base/put-off.rkt")
(define-runtime-path collector "../rally/private/base/start-collector.rkt")
(define-runtime-path work "../rally/private/host/native/driver/work.rkt")
;; what the places of the test below run: all of Rally, a start that ends when it is told to, and garbage
(module in-place racket/base
  (require racket/place)
  (provide start)
  (define (start channel)
    (define-values (main memory) (apply values (place-channel-get channel)))
    (dynamic-require main #f)
    (place-channel-put channel 'loaded)
    (place-channel-get channel)
    ((dynamic-require memory 'give-back-memory!))
    (for ([_ 100]) (make-bytes 1000000))
    (place-channel-put channel 'over)))
(module+ test
  (define (tried . program)
    (define out (open-output-string))
    (define said (open-output-string))
    (define ok? (parameterize ([current-output-port out] [current-error-port said] [current-input-port (open-input-string "")]
                               [current-environment-variables (environment-variables-copy (current-environment-variables))])
                  (putenv "RALLY_HOST" "headless")
                  (system* (find-exe) "-l" "racket/base" "-l" "ffi/unsafe/vm" "-e"
                           (format "~s" `(begin (define (now name) ((vm-primitive name))) ,@program (writeln (list (now 'collect-trip-bytes) (now 'heap-reserve-ratio))))))))
    (check-true ok? (get-output-string said))
    (read (open-input-string (get-output-string out))))
  (when (eq? (system-type 'vm) 'chez-scheme)
    (define usual (tried '(void)))
    (define rally `(dynamic-require (string->path ,(path->string main)) #f))
    (define (from name) `(dynamic-require (string->path ,(path->string main)) ',name))
    ;; in small pieces: Racket 9.0 collects far less often for large ones
    (define (allocate mb) `(for ([_ ,(* mb 1000)]) (make-bytes 1000)))
    (define megabyte (* 1024 1024))
    (define count-large '(begin (define large 0) (define heard (make-log-receiver (current-logger) 'debug 'GC))
                                (define (count!) (let loop () (define v (sync/timeout 0 heard)) (when v (when (regexp-match? #rx"MAJ|min[1-9]" (vector-ref v 1)) (set! large (add1 large))) (loop))))))
    (test-case "while a program starts what is new is collected, every 32 MB, and nothing older"
      (check-equal? (car (tried rally)) (* 32 megabyte))
      (check-equal? (tried rally count-large (allocate 1000) '(count!) '(unless (zero? large) (error "older things were collected" large)))
                    (list (* 32 megabyte) (cadr usual))))
    (test-case "a program that never opens a window has the usual collector again, after 128 collections or with 768 MB in use"
      (check-equal? (tried rally (allocate 4600)) usual)
      (check-equal? (tried rally '(define kept (for/list ([_ 850]) (make-bytes 1000000 1))) '(void (length kept)) (allocate 40)) usual))
    (test-case "a program can have it so before the rest of it is read"
      (check-equal? (tried `(dynamic-require (string->path ,(path->string startup)) #f)) (list (* 32 megabyte) (cadr usual))))
    (test-case "a second instance of Rally, as a place or a namespace has, leaves the collector whole when both starts are over"
      (define (instance name) `(define ,name (parameterize ([current-namespace (make-base-empty-namespace)]) (dynamic-require (string->path ,(path->string collector)) 'end-start!))))
      (for ([ends '(((one) (two)) ((two) (one)))])
        (check-equal? (apply tried `(,(instance 'one) ,(instance 'two) ,@ends ,(allocate 200))) usual))
      ;; and one that comes later does not begin the start again
      (check-equal? (tried (instance 'one) '(one) (instance 'two) (allocate 200)) usual))
    (test-case "places and a second namespace can load all of Rally at once, and each end its start"
      (define (own-end) `(parameterize ([current-namespace other]) ((dynamic-require (string->path ,(path->string memory)) 'give-back-memory!))))
      (check-equal?
       (cadr (tried '(require racket/place) '(define other (make-base-empty-namespace))
                    `(define places (for/list ([_ 2]) (dynamic-place '(submod (file ,(path->string here)) in-place) 'start)))
                    `(for ([p places]) (place-channel-put p (list (string->path ,(path->string main)) (string->path ,(path->string memory)))))
                    rally `(parameterize ([current-namespace other]) (dynamic-require (string->path ,(path->string main)) #f))
                    '(for ([p places]) (place-channel-get p))
                    '(place-channel-put (car places) 'end) '(place-channel-get (car places)) (allocate 100)
                    (own-end) (allocate 100)
                    '(place-channel-put (cadr places) 'end) '(place-channel-get (cadr places)) (allocate 100)
                    `((dynamic-require (string->path ,(path->string memory)) 'give-back-memory!)) (allocate 200)
                    '(for ([p places]) (place-wait p))))
       0.25))
    (test-case "a window left alone gives the empty memory back, once"
      (define open `(,(from 'open-window) (,(from 'text) "Hello") #:width 200 #:height 100))
      (define own `((dynamic-require (string->path ,(path->string window)) 'current-host-loop) 'own))
      (define given-back '(let wait ([n 300]) (unless (or (zero? n) (< (now 'heap-reserve-ratio) 1)) (sleep 0.1) (wait (sub1 n)))))
      (check-equal? (tried rally own `(void ,open) given-back) (list (car usual) 0.25)))
    (test-case "what a start leaves is collected in the first two pauses, and then no more (#702)"
      (define open `(,(from 'open-window) (,(from 'text) "Hello") #:width 200 #:height 100))
      (tried rally `((dynamic-require (string->path ,(path->string window)) 'current-host-loop) 'own)
             '(define full (make-log-receiver (current-logger) 'debug 'GC))
             '(define (next! s) (let ([until (+ (current-inexact-milliseconds) (* 1000 s))])
                                  (let loop () (define v (sync/timeout (max 0 (/ (- until (current-inexact-milliseconds)) 1000)) full))
                                    (and v (or (regexp-match? #rx"MAJ" (vector-ref v 1)) (loop))))))
             `(void ,open)
             '(unless (next! 30) (error "not collected in the first pause"))
             '(unless (next! 30) (error "not collected in the second"))
             '(when (next! 4) (error "collected a third time"))))
    (test-case "what is let go of later is given back once the program rests, and not while somebody is at it (#676)"
      (define (of file name) `(dynamic-require (string->path ,(path->string file)) ',name))
      (define open `(,(from 'open-window) (,(from 'text) "Hello") #:width 200 #:height 100))
      (define own `((dynamic-require (string->path ,(path->string window)) 'current-host-loop) 'own))
      (check-equal?
       (tried rally own `(void ,open)
              `(define worth? ,(of memory 'worth-giving-back?))
              `(define (input!) (,(from 'call-soon) (lambda () (,(of work 'note-last-input!) (car (,(of work 'all-works)))))))
              '(define (within? s ok?) (let wait ([n (* 20 s)]) (cond [(ok?) #t] [(zero? n) #f] [else (sleep 0.05) (wait (sub1 n))])))
              '(define first? (within? 30 (lambda () (< (now 'heap-reserve-ratio) 1))))
              '(sleep 0.5)
              '(define rested? (not (worth?)))
              '(for ([_ 600]) (make-bytes 1000000))
              '(define then? (worth?))
              ;; an input every tenth of a second keeps it off
              '(define kept? (for/and ([_ 25]) (input!) (sleep 0.1) (worth?)))
              ;; asked once a second: a sleep of 50 ms allocates over 100 KB in Racket 9.0 and 9.1, so asking more often is a program at work
              '(define given? (let wait ([n 60]) (cond [(not (worth?)) #t] [(zero? n) #f] [else (sleep 1) (wait (sub1 n))])))
              '(writeln (list first? rested? then? kept? given?)))
       '(#t #t #t #t #t)))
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
                    (for ([_ 300])
                      (void (make-vector 2000000 0))
                      (for ([_ 40000]) (vector-set! recent at (make-bytes 300)) (set! at (modulo (add1 at) 60000)))
                      (set! most (max most (now 'current-memory-bytes))))
                    (let ([n (count!)]) (unless (zero? n) (error "collected while somebody typed" n)))
                    (writeln (list (quotient (- most at-first) 1000000)))))))
      ;; after a full collection, and before the first
      (for ([before (list `((dynamic-require (string->path ,(path->string memory)) 'give-back-memory!))
                          `((dynamic-require (string->path ,(path->string collector)) 'end-start!)))])
        (define more (grown before))
        ;; on Windows a block has room for one small thing beside the large one, which keeps some 2 in 100 blocks
        (check-true (< more (if (eq? (system-type) 'windows) 600 250)) (format "~a MB more" more))))
    (test-case "the pause before a full collection is as much longer as the collection is (#733)"
      (define open `(,(from 'open-window) (,(from 'text) "Hello") #:width 200 #:height 100))
      (define (of file name) `(dynamic-require (string->path ,(path->string file)) ',name))
      (tried rally `((dynamic-require (string->path ,(path->string window)) 'current-host-loop) 'own) `(void ,open)
             '(let wait ([n 300]) (unless (or (zero? n) (< (now 'heap-reserve-ratio) 1)) (sleep 0.1) (wait (sub1 n))))
             '(define many (for/list ([i 6000000]) (cons i i)))      ; slow to go over, unlike large things
             `(,(of memory 'give-back-memory!)) '(sleep 0.5) count-full
             `(define takes (,(of memory 'full-collection-takes)))
             `(define (input!) (,(from 'call-soon) (lambda () (,(of work 'note-last-input!) (car (,(of work 'all-works)))))))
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
             '(let wait ([i 900]) (define m (count!)) (cond [(positive? m) (void)] [(zero? i) (error "not collected in a pause")] [else (sleep 0.05) (wait (sub1 i))]))))
    (test-case "a program that turns the loop itself has its collector as it was"
      (define open `(,(from 'open-window) (,(from 'text) "Hello") #:width 200 #:height 100))
      (check-equal? (cadr (tried rally `(void ,open) '(sleep 1.5))) (cadr usual)))))
