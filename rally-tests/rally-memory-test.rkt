#lang racket/base
;; When Racket's collector works in a program with windows (rally #431, #450, #676, #681, #685; base/start-collector.rkt, base/memory.rkt): on what is new alone while it
;; starts; on everything once when its first window has been left alone; and again when enough has been allocated since to be worth it. In processes of their own, as
;; each start happens once in one.
(require rackunit racket/runtime-path (only-in ffi/unsafe/vm vm-primitive) "collector-runs.rkt")
(define-runtime-path here "rally-memory-test.rkt")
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
    (test-case "the two collections after a start hold no second copy of what is in use, and later ones work as Racket's own"
      (define both-collections
        `(begin (define (most) (now 'maximum-memory-bytes)) (define give-back! (dynamic-require (string->path ,(path->string memory)) 'give-back-memory!))
                (define before (most)) (give-back!) (give-back!)
                (when (> (- (most) before) (* 20 1024 1024))      ; with a copy it is 35 and more, else none or, on Windows, 11
                   (error "more was held for a moment" (- (most) before)))))
      ;; as it is in this process, where nothing of Rally's has collected
      (define usual-place ((vm-primitive 'in-place-minimum-generation)))
      (void (tried rally both-collections `(unless (eqv? (now 'in-place-minimum-generation) ,usual-place) (error "left as it was for the start")))))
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
    (test-case "a program that turns the loop itself has its collector as it was"
      (define open `(,(from 'open-window) (,(from 'text) "Hello") #:width 200 #:height 100))
      (check-equal? (cadr (tried rally `(void ,open) '(sleep 1.5))) (cadr usual)))))
