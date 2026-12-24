#lang racket/base
;; A small D-Bus client, in Racket: one method called on the session bus, over a connection of its own. It speaks to the bus's
;; socket (the D-Bus specification, "Message Protocol" and "Authentication Protocol"), so nothing here blocks Racket's other
;; threads, and no program or C library is needed. The arguments are strings and lists of strings, which is all that rally-platform sends.
(require racket/contract/base racket/match racket/string racket/unix-socket net/uri-codec)
(provide
 (contract-out
  ;; #t: the method answered; #f: there is no bus, nothing of that name, or it answered with an error; 'late: no answer in time
  [session-bus-call (->* (#:to string? #:path string? #:interface string? #:method string? #:user exact-nonnegative-integer?)
                         (#:timeout (>/c 0)) #:rest (listof (or/c string? (listof string?))) (or/c boolean? 'late))]
  [bus-socket-paths (-> (or/c #f string?) (or/c #f string?) (listof bytes?))]))

;; ---- the bus --------------------------------------------------------------------------------

;; Where the session bus listens: address is $DBUS_SESSION_BUS_ADDRESS, "unix:path=/run/user/1000/bus" or several with ";"
;; between them, and runtime-dir $XDG_RUNTIME_DIR, which has it where the variable is missing.
(define (bus-socket-paths address runtime-dir)
  (if address
      (for*/list ([one (in-list (string-split address ";"))]
                  [rest (in-value (regexp-match #rx"^unix:(.*)$" one))] #:when rest
                  [part (in-list (string-split (cadr rest) ","))]
                  [m (in-value (regexp-match #rx"^(path|abstract)=(.*)$" part))] #:when m)
        (define name (string->bytes/utf-8 (uri-decode (caddr m))))
        (if (equal? (cadr m) "abstract") (bytes-append #"\0" name) name))
      (if runtime-dir (list (path->bytes (build-path runtime-dir "bus"))) '())))

(define (connect)
  (for/or ([p (in-list (bus-socket-paths (getenv "DBUS_SESSION_BUS_ADDRESS") (getenv "XDG_RUNTIME_DIR")))])
    (with-handlers ([exn:fail? (lambda (_) #f)])
      (define-values (in out) (unix-socket-connect (if (eqv? (bytes-ref p 0) 0) p (bytes->path p))))
      (cons in out))))

(define (session-bus-call #:to to #:path path #:interface interface #:method method #:user user #:timeout [timeout 5] . args)
  (define all (make-custodian))
  (define answered (make-channel))
  (parameterize ([current-custodian all])
    (thread
     (lambda ()
       (channel-put answered
                    (with-handlers ([exn:fail? (lambda (e) (log-info "rally/platform: D-Bus: ~a" (exn-message e)) #f)])
                      (match (connect)
                        [(cons in out)
                         (greet! in out user)
                         (define bus "org.freedesktop.DBus")
                         (and (call! in out 1 bus "/org/freedesktop/DBus" bus "Hello" '())
                              (call! in out 2 to path interface method args))]
                        [#f #f]))))))
  (define answer (sync/timeout timeout (wrap-evt answered list)))
  (custodian-shutdown-all all)
  (if answer (car answer) 'late))

;; Says who we are, which the bus checks against the socket's own word for it.
(define (greet! in out user)
  (define name (apply string-append (for/list ([c (in-string (number->string user))]) (number->string (char->integer c) 16))))
  (write-bytes (string->bytes/latin-1 (format "\0AUTH EXTERNAL ~a\r\n" name)) out)
  (flush-output out)
  (define said (read-bytes-line in 'return-linefeed))
  (unless (and (bytes? said) (regexp-match? #rx#"^OK " said)) (error 'session-bus-call "the bus refused: ~a" said))
  (write-bytes #"BEGIN\r\n" out))

;; Sends a call and reads up to its answer: #t for a return, #f for an error.
(define (call! in out serial to path interface method args)
  (write-bytes (call-message serial to path interface method args) out)
  (flush-output out)
  (let loop ()
    (define-values (type answers) (read-message in))
    (cond [(eqv? answers serial) (eqv? type 2)]
          [else (loop)])))

;; ---- messages -------------------------------------------------------------------------------
;;
;; A message is a fixed head of 12 bytes, its fields (an array of a code and a variant each), zeros to a whole 8 bytes, and the
;; body. Each value starts at a multiple of its size, counted from the message's start.

(define (u32 n) (integer->integer-bytes n 4 #f #f))
(define (padding at size) (make-bytes (modulo (- at) size) 0))

;; A writer: bytes put one after another, each at its own multiple.
(define (put! o size bs) (write-bytes (padding (file-position o) size) o) (write-bytes bs o) (void))
(define (put-string! o s)
  (define bs (string->bytes/utf-8 s))
  (put! o 4 (u32 (bytes-length bs)))
  (put! o 1 bs) (put! o 1 #"\0"))
(define (put-signature! o s) (put! o 1 (bytes (string-length s))) (put! o 1 (string->bytes/latin-1 s)) (put! o 1 #"\0"))

(define (body-of args)
  (define o (open-output-bytes))
  (for ([a (in-list args)])
    (cond
      [(string? a) (put-string! o a)]
      [else
       (define items (body-of a))     ; both start at a multiple of 4, so the places in them agree
       (put! o 4 (u32 (bytes-length items)))
       (put! o 1 items)]))
  (get-output-bytes o))
(define (signature-of args) (string-append* (for/list ([a (in-list args)]) (if (string? a) "s" "as"))))

(define (call-message serial to path interface method args)
  (define body (body-of args))
  (define o (open-output-bytes))
  (put! o 1 (bytes (char->integer #\l) 1 0 1))      ; little-endian, a call, no flags, version 1
  (put! o 4 (u32 (bytes-length body)))
  (put! o 4 (u32 serial))
  (put! o 4 (u32 0))                                ; how long the fields are, which is known once they are there
  (define start (file-position o))
  (define (field! code type value)
    (put! o 8 (bytes code))
    (put-signature! o type)
    (if (equal? type "g") (put-signature! o value) (put-string! o value)))
  (field! 1 "o" path)
  (field! 2 "s" interface)
  (field! 3 "s" method)
  (field! 6 "s" to)
  (unless (null? args) (field! 8 "g" (signature-of args)))
  (define end (file-position o))
  (put! o 8 #"")
  (define head (get-output-bytes o))
  (bytes-copy! head (- start 4) (u32 (- end start)))
  (bytes-append head body))

;; -> its type (2 a return, 3 an error) and the serial of the call it answers, or #f
(define (read-message in)
  (define (more n) (define bs (read-bytes n in))
    (if (and (bytes? bs) (= (bytes-length bs) n)) bs (error 'session-bus-call "the bus hung up")))
  (define head (more 16))
  (define big? (eqv? (bytes-ref head 0) (char->integer #\B)))
  (define (number bs at) (integer-bytes->integer bs #f big? at (+ at 4)))
  (define fields (more (number head 12)))
  (more (+ (bytes-length (padding (bytes-length fields) 8)) (number head 4)))
  (values (bytes-ref head 1) (answered-serial fields number)))

;; The fields begin at 16, a multiple of 8, so places in them count alike. Field 5 is the serial, a number; the others are text.
(define (answered-serial fields number)
  (define (up at size) (+ at (modulo (- at) size)))
  (let loop ([at 0])
    (cond
      [(>= at (bytes-length fields)) #f]
      [else
       (define type (integer->char (bytes-ref fields (+ at 2))))      ; after the code and the signature's length, 1
       (define value (+ at 4))
       (cond
         [(eqv? (bytes-ref fields at) 5) (number fields (up value 4))]
         [else
          (loop (up (case type
                      [(#\g) (+ value 2 (bytes-ref fields value))]
                      [(#\u) (+ (up value 4) 4)]
                      [else (+ (up value 4) 4 (number fields (up value 4)) 1)])
                    8))])])))

(module+ test
  (require rackunit)
  (check-equal? (bus-socket-paths "unix:path=/run/user/1000/bus" #f) '(#"/run/user/1000/bus"))
  (check-equal? (bus-socket-paths "tcp:host=x;unix:abstract=/tmp/a%20b,guid=12" "/run") '(#"\0/tmp/a b"))
  (check-equal? (bus-socket-paths #f "/run/user/7") (list (path->bytes (build-path "/run/user/7" "bus"))))
  (check-equal? (bus-socket-paths #f #f) '())
  (check-equal? (body-of '(("ab" "c") "")) #"\16\0\0\0\2\0\0\0ab\0\0\1\0\0\0c\0\0\0\0\0\0\0\0"))
