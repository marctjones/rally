#lang racket/base
;; What an application and an extension in a process of its own say to each other (layer 4, which loads nothing that draws; docs/DESIGN.md section 9, rally #503).
;;
;;   (value->message v)          bytes: v, plain data, as a message with its length before it. An exn:fail for what the wire can't carry
;;   (write-value v out)         that, written and flushed
;;   (read-message in)           the bytes of the next one, without its length, or eof. An exn:fail for one that is too long
;;   (message-value bytes)       what it says. An exn:fail for one that holds too much, is too deep, or is no message
;;   (read-value in)             both in one
;; An extension's side sends the version of all this first; the application ends one with another version.
;;
;; Neither Racket's reader nor fasl: a few bytes make a number of any size there, and a structure of any kind. Here an exact number is of
;; 64 bits, or two of them, and the only structures are those that a view and its events are made of.
;;
;; A value is a byte that says what it is, and then: a count of 32 bits for what has parts or letters; 64 bits for a number.
(require racket/fixnum "../tree/view-values.rkt")
(provide wire-version value->message write-value read-message message-value read-value most-message-bytes most-values most-depth)

(define wire-version 1)
(define most-message-bytes (* 8 1024 1024))
(define most-values 500000)
(define most-depth 100)

;; name -> (cons constructor how many parts). Their order is the wire's: a new one goes to the end
(define structs
  (vector (vector 'description description 4) (vector 'item item* 9) (vector 'action-data action-data* 6)
          (vector 'drag-description drag-description* 6) (vector 'row-drag-description row-drag-description* 3) (vector 'drop-description drop-description* 4)
          (vector 'dropped dropped 5) (vector 'text-edited text-edited 3) (vector 'rich-text-edited rich-text-edited 4) (vector 'text-selected text-selected 4)
          (vector 'cells-edited cells-edited 3) (vector 'columns-moved columns-moved 5) (vector 'cells-dropped cells-dropped 6)
          (vector 'cell-data cell-data* 5) (vector 'view-event view-event 3)
          ;; why something is off (tree/action.rkt's off-because), which has no offer here: that would be a procedure
          (vector 'off (lambda (why offer) (make-prefab-struct 'off why offer)) 2)))
(define numbers (for/hasheq ([s (in-vector structs)] [i (in-naturals)]) (values (vector-ref s 0) i)))

(define (wrong what . more) (raise (exn:fail (string-append "extension: " (apply format what more)) (current-continuation-marks))))
(define (small? n) (and (exact-integer? n) (<= (- (expt 2 63)) n (sub1 (expt 2 63)))))

;; ---- writing ----------------------------------------------------------------------------------------

(define (value->message v)
  (define out (open-output-bytes))
  (write-bytes (bytes 0 0 0 0) out)
  (define (count! tag n) (write-byte tag out) (write-bytes (integer->integer-bytes n 4 #f #t) out))
  (define (text! tag b) (count! tag (bytes-length b)) (write-bytes b out))
  (define (number! n) (write-bytes (integer->integer-bytes n 8 #t #t) out))
  (let put ([v v])
    (cond
      [(null? v) (write-byte 0 out)]
      [(eq? v #t) (write-byte 1 out)]
      [(not v) (write-byte 2 out)]
      [(small? v) (write-byte 3 out) (number! v)]
      [(flonum? v) (write-byte 4 out) (write-bytes (real->floating-point-bytes v 8 #t) out)]
      [(and (rational? v) (exact? v) (small? (numerator v)) (small? (denominator v))) (write-byte 5 out) (number! (numerator v)) (number! (denominator v))]
      [(string? v) (text! 6 (string->bytes/utf-8 v))]
      [(symbol? v) (text! 7 (string->bytes/utf-8 (symbol->string v)))]
      [(keyword? v) (text! 8 (string->bytes/utf-8 (keyword->string v)))]
      [(bytes? v) (text! 9 v)]
      [(path? v) (text! 10 (path->bytes v))]
      [(char? v) (text! 11 (string->bytes/utf-8 (string v)))]
      [(void? v) (write-byte 12 out)]
      [(list? v) (count! 13 (length v)) (for-each put v)]
      [(pair? v) (write-byte 14 out) (put (car v)) (put (cdr v))]
      [(vector? v) (count! 15 (vector-length v)) (for ([x (in-vector v)]) (put x))]
      [(hash? v) (count! (cond [(hash-eq? v) 16] [(hash-equal? v) 17] [else (wrong "it can't send a table of this kind: ~e" v)]) (hash-count v))
                 (for ([(k x) (in-hash v)]) (put k) (put x))]
      [(hash-ref numbers (prefab-struct-key v) #f) => (lambda (i) (write-byte 18 out) (write-byte i out) (for ([x (in-vector (struct->vector v) 1)]) (put x)))]
      [else (wrong "it can't send ~e" v)]))
  (define all (get-output-bytes out #t))
  (define n (- (bytes-length all) 4))
  (when (> n most-message-bytes) (wrong "a message of ~a bytes is too long: at most ~a" n most-message-bytes))
  (integer->integer-bytes n 4 #f #t all 0)
  all)

(define (write-value v out)
  (write-bytes (value->message v) out)
  (flush-output out))

;; ---- reading ----------------------------------------------------------------------------------------

(define (read-value in)
  (define b (read-message in))
  (if (eof-object? b) b (message-value b)))
(define (read-message in)
  (define head (read-bytes 4 in))
  (cond
    [(or (eof-object? head) (< (bytes-length head) 4)) eof]
    [else
     (define n (integer-bytes->integer head #f #t))
     (when (> n most-message-bytes) (wrong "a message of ~a bytes is too long" n))
     (define b (read-bytes n in))
     (if (and (bytes? b) (= (bytes-length b) n)) b eof)]))

(define (message-value b)
  (define end (bytes-length b))
  (define at 0)
  (define left most-values)
  (define (short) (wrong "a message ends in the middle"))
  (define (take! n) (define from at) (when (fx> n (fx- end at)) (short)) (set! at (fx+ at n)) from)
  (define (byte!) (bytes-ref b (take! 1)))
  (define (count!)
    (define n (integer-bytes->integer b #f #t (take! 4) at))
    (when (> n (- end at)) (short))                 ; each part has a byte at least: no room is made for more than there can be
    n)
  (define (number!) (define from (take! 8)) (integer-bytes->integer b #t #t from (fx+ from 8)))
  (define (text!) (define n (count!)) (define from (take! n)) (bytes->string/utf-8 b #\? from (fx+ from n)))
  (define (raw!) (define n (count!)) (define from (take! n)) (subbytes b from (fx+ from n)))
  (define v
    (let get ([deep 0])
      (when (fx> deep most-depth) (wrong "a message is more than ~a deep" most-depth))
      (set! left (fx- left 1))
      (when (fx< left 0) (wrong "a message holds more than ~a values" most-values))
      (define in (fx+ deep 1))
      (case (byte!)
        [(0) '()]
        [(1) #t]
        [(2) #f]
        [(3) (number!)]
        [(4) (floating-point-bytes->real b #t (take! 8) at)]
        [(5) (let* ([top (number!)] [bottom (number!)]) (if (positive? bottom) (/ top bottom) (wrong "a number over zero")))]
        [(6) (string->immutable-string (text!))]
        [(7) (string->symbol (text!))]
        [(8) (string->keyword (text!))]
        [(9) (bytes->immutable-bytes (raw!))]
        [(10) (let ([p (raw!)]) (if (or (equal? p #"") (for/or ([x (in-bytes p)]) (eqv? x 0))) (wrong "it is no path") (bytes->path p)))]
        [(11) (let ([s (text!)]) (if (= (string-length s) 1) (string-ref s 0) (wrong "it is no character")))]
        [(12) (void)]
        [(13) (let ([n (count!)]) (let loop ([n n] [all '()]) (if (fx= n 0) (reverse all) (loop (fx- n 1) (cons (get in) all)))))]
        [(14) (let* ([a (get in)] [d (get in)]) (cons a d))]
        [(15) (let ([n (count!)]) (vector->immutable-vector (for/vector #:length n ([_ (in-range n)]) (get in))))]
        [(16) (let ([n (count!)]) (for/fold ([h (hasheq)]) ([_ (in-range n)]) (let* ([k (get in)] [x (get in)]) (hash-set h k x))))]
        [(17) (let ([n (count!)]) (for/fold ([h (hash)]) ([_ (in-range n)]) (let* ([k (get in)] [x (get in)]) (hash-set h k x))))]
        [(18) (let ([i (byte!)])
                (unless (< i (vector-length structs)) (wrong "a structure of no known kind"))
                (define s (vector-ref structs i))
                (define parts (for/list ([_ (in-range (vector-ref s 2))]) (get in)))
                (apply (vector-ref s 1) parts))]
        [else (wrong "a value of no known kind")])))
  (unless (= at end) (wrong "a message is longer than what it says"))
  v)
