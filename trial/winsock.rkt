#lang racket/base
;; TRIAL. A local (AF_UNIX) stream socket by the system's own calls, made into Racket ports by Racket's own socket ports.
;; The same code on Windows (ws2_32) and Linux, so that Racket's half can be tried on both.
(require (rename-in ffi/unsafe [-> -->]) ffi/unsafe/port ffi/unsafe/schedule ffi/unsafe/os-thread ffi/unsafe/custodian)
(provide (all-defined-out))
(define win? (eq? (system-type 'os) 'windows))
(define ws (if win? (ffi-lib "ws2_32") #f))
(define k32 (and win? (ffi-lib "kernel32")))
(define-syntax-rule (def id name type) (define id (get-ffi-obj name ws type)))
(define _sock (if win? _intptr _int))
(define err (if win? 'windows 'posix))
(def c-socket "socket" (_fun _int _int _int --> _sock))
(def c-bind "bind" (_fun #:save-errno err _sock _pointer _int --> _int))
(def c-listen "listen" (_fun #:save-errno err _sock _int --> _int))
(def c-accept "accept" (_fun #:save-errno err _sock _pointer _pointer --> _sock))
(def c-connect "connect" (_fun #:save-errno err #:blocking? #t _sock _pointer _int --> _int))
(define c-close (get-ffi-obj (if win? "closesocket" "close") ws (_fun _sock --> _int)))
(define c-poll (get-ffi-obj (if win? "WSAPoll" "poll") ws (_fun #:blocking? #t _pointer _ulong _int --> _int)))
(define (nonblocking! s)
  (if win?
      ((get-ffi-obj "ioctlsocket" ws (_fun _intptr _long (_ptr i _ulong) --> _int)) s (- #x8004667E #x100000000) 1)
      ((get-ffi-obj "fcntl" #f (_fun #:varargs-after 2 _sock _int _int --> _int)) s 4 #o4000)))
(when win? (void ((get-ffi-obj "WSAStartup" ws (_fun _ushort _pointer --> _int)) #x0202 (malloc 1024 'raw))))
(define (address path)
  (define b (if (path? path) (string->bytes/utf-8 (path->string path)) path))
  (when (> (bytes-length b) 107) (error "path too long"))
  (define p (malloc 110 'atomic-interior))
  (memset p 0 110)
  (ptr-set! p _ushort 1)
  (memcpy (ptr-add p 2) b (bytes-length b))
  p)
(define (check who r) (unless (zero? r) (error who "system error ~a" (saved-errno))))
(define (listen-at path)
  (define s (c-socket 1 1 0))
  (when (= s -1) (error "socket"))
  (check 'bind (c-bind s (address path) 110))
  (check 'listen (c-listen s 16))
  (nonblocking! s)
  s)
(define (racket-ports s) (unsafe-socket->port s #"local-socket" '()))          ; Racket's own: crashes in 9.3 (CS)
(define (handle-ports s) (unsafe-file-descriptor->port s #"local-socket" '(read write)))   ; what racket/unix-socket does

;; An OS thread for one socket and one direction, made when first needed. It sleeps in the system's poll() until the socket is ready, and has Racket's scheduler look again.
(struct waker (s kind go signal [armed #:mutable] [started #:mutable] [over #:mutable]))
(define (make-waker s kind) (waker s kind (make-os-semaphore) (unsafe-make-signal-received) #f #f #f))
(define POLL (if win? (hasheq 'read #x0100 'write #x0010) (hasheq 'read 1 'write 4)))
(define (wake-when-ready! w)
  (unless (waker-armed w)
    (set-waker-armed! w #t)
    (unless (waker-started w) (set-waker-started! w #t) (call-in-os-thread (lambda () (watch w))))
    (os-semaphore-post (waker-go w))))
(define (watch w)
  (define fds (malloc 16 'raw))
  (let wait ()
    (os-semaphore-wait (waker-go w))
    (let again ()
      (cond [win? (ptr-set! fds _intptr (waker-s w)) (ptr-set! (ptr-add fds 8) _short (hash-ref POLL (waker-kind w))) (ptr-set! (ptr-add fds 10) _short 0)]
            [else (ptr-set! fds _int (waker-s w)) (ptr-set! (ptr-add fds 4) _short (hash-ref POLL (waker-kind w))) (ptr-set! (ptr-add fds 6) _short 0)])
      (when (and (not (waker-over w)) (eqv? 0 (c-poll fds 1 500))) (again)))
    (set-waker-armed! w #f)
    ((waker-signal w))
    (if (waker-over w) (free fds) (wait))))
(define (end-waker! w) (set-waker-over! w #t) (os-semaphore-post (waker-go w)))

(def c-recv "recv" (_fun #:save-errno err _sock _pointer _int _int --> _int))
(def c-send "send" (_fun #:save-errno err _sock _pointer _int _int --> _int))
(def c-shutdown "shutdown" (_fun _sock _int --> _int))
(define (again? e) (and (memv e (if win? '(10035) '(11 4))) #t))
(define size 65536)
(struct ready-evt (test w) #:property prop:evt
  (unsafe-poller (lambda (self k) (cond [((ready-evt-test self)) (values (list 0) #f)] [else (when k (wake-when-ready! (ready-evt-w self))) (values #f self)]))))
(define (ports s)
  (define r (make-waker s 'read)) (define w (make-waker s 'write))
  (define open 2)
  (define (closed! how wk) (end-waker! wk) (set! open (sub1 open)) (if (zero? open) (c-close s) (c-shutdown s how)) (void))
  (define raw (malloc size 'raw)) (define out-raw (malloc size 'raw))
  (define one (malloc 1 'raw))
  (define (readable?) (define n (c-recv s one 1 2)) (not (and (= n -1) (again? (saved-errno)))))     ; MSG_PEEK
  (define readable (ready-evt readable? r))
  (define in
    (make-input-port 'local-socket
      (lambda (b)
        (define n (c-recv s raw (min size (bytes-length b)) 0)) (define e (saved-errno))
        (cond [(> n 0) (memcpy b raw n) n] [(zero? n) eof] [(again? e) readable]
              [else (raise (exn:fail:network:errno (format "local socket: reading: system error ~a" e) (current-continuation-marks) (cons e err)))]))
      #f (lambda () (closed! 0 r) (free raw))))
  (define out-ready (ready-evt (lambda () (unsafe-poll-write s)) w))
  (define out
    (make-output-port 'local-socket always-evt
      (lambda (b from to no-wait? breakable?)
        (cond
          [(= from to) 0]
          [else
           (define n0 (min size (- to from)))
           (memcpy out-raw (let ([x (subbytes b from (+ from n0))]) x) n0)
           (let try ()
             (define n (c-send s out-raw n0 (if win? 0 #x4000))) (define e (saved-errno))
             (cond [(> n 0) n]
                   [(not (again? e)) (raise (exn:fail:network:errno (format "local socket: writing: system error ~a" e) (current-continuation-marks) (cons e err)))]
                   [no-wait? #f]
                   [else (if breakable? (sync/enable-break out-ready) (sync out-ready)) (memcpy out-raw (subbytes b from (+ from n0)) n0) (try)]))]))
      (lambda () (closed! 1 w) (free out-raw))))
  (register-custodian-shutdown in close-input-port) (register-custodian-shutdown out close-output-port)   ; a real one takes this back at close
  (values in out))
(define wfds (malloc 16 'raw))
(define c-poll0 (get-ffi-obj (if win? "WSAPoll" "poll") ws (_fun _pointer _ulong _int --> _int)))
(define (unsafe-poll-write s)   ; only within the scheduler, so one at a time
  (cond [win? (ptr-set! wfds _intptr s) (ptr-set! (ptr-add wfds 8) _short 16) (ptr-set! (ptr-add wfds 10) _short 0)]
        [else (ptr-set! wfds _int s) (ptr-set! (ptr-add wfds 4) _short 4) (ptr-set! (ptr-add wfds 6) _short 0)])
  (not (eqv? 0 (c-poll0 wfds 1 0))))
(define (connect-raw path)
  (define s (c-socket 1 1 0))
  (define r (c-connect s (address path) 110))
  (define e (saved-errno))
  (unless (zero? r) (c-close s) (error 'connect "system error ~a" e))
  (nonblocking! s)
  s)
(define (connect-to path) (ports (connect-raw path)))
(define (try-accept l) (define s (c-accept l #f #f)) (and (not (= s -1)) (begin (nonblocking! s) s)))
;; Three ways to wait for a caller. Each gives the accepted socket.
(define polls (box 0))
(struct waiting (l wake) #:property prop:evt
  (unsafe-poller (lambda (self w)
    (set-box! polls (add1 (unbox polls)))
    (define s (try-accept (waiting-l self)))
    (cond [s (values (list s) #f)]
          [else (when w ((waiting-wake self) w)) (values #f self)]))))
(define (accept-by-racket l) (waiting l (lambda (w) (unsafe-poll-ctx-fd-wakeup w l 'read))))
(define (accept-by-timer l) (waiting l (lambda (w) (unsafe-poll-ctx-milliseconds-wakeup w (+ 20.0 (current-inexact-monotonic-milliseconds))))))
;; An OS thread sleeps in poll() and wakes Racket
(define (accept-by-thread l) (define w (make-waker l 'read)) (waiting l (lambda (_) (wake-when-ready! w))))
;; Who is at the other end, by the system's word (Windows)
(define (peer-pid s)
  (define out (malloc 4 'atomic-interior)) (ptr-set! out _uint32 0)
  (define n (malloc 4 'atomic-interior)) (ptr-set! n _uint32 0)
  (define r ((get-ffi-obj "WSAIoctl" ws (_fun #:save-errno 'windows _intptr _uint32 _pointer _uint32 _pointer _uint32 _pointer _pointer _pointer --> _int))
             s #x58000100 #f 0 out 4 n #f #f))
  (list 'result r 'error (saved-errno) 'pid (ptr-ref out _uint32) 'bytes-said (ptr-ref n _uint32)))
