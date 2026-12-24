#lang racket/base
;; That Racket survives what host/native/turns.rkt does, which its documentation does not promise
;; (docs/DESIGN.md §9, rally #155): 600 times a callback leaves the atomic mode it was entered in, while a
;; loop of the OS is on the stack, and other threads sleep, collect, raise and are called back themselves.
;; A process of its own, since a Racket that breaks this crashes or hangs: rally-tests/rally-turns-test.rkt runs
;; it. It opens no window and needs no display.
(require rackunit racket/list ffi/unsafe ffi/unsafe/atomic "../../rally/private/host/native/turns.rkt" "../../rally/private/host/native/callback.rkt")

(define yields 600)
(eprintf "turns: Racket ~a (~a) on ~a ~a\n" (version) (system-type 'vm) (system-type 'os) (system-type 'arch))

;; ---- the other threads ---------------------------------------------------------------------------
(define compare-type (callback-type (_fun #:atomic? #t _pointer _pointer -> _int) 0))
(define qsort (get-ffi-obj 'qsort (if (eq? (system-type 'os) 'windows) (ffi-lib "msvcrt") #f)
                           (_fun _pointer _size _size _fpointer -> _void)))
;; sorts l in C, calling each at every comparison
(define (c-sort l each)
  (define p (malloc 'raw (* 4 (length l))))
  (for ([v (in-list l)] [i (in-naturals)]) (ptr-set! p _int32 i v))
  (define compare (foreign-callback (lambda (a b) (each) (- (ptr-ref a _int32) (ptr-ref b _int32))) compare-type))
  (qsort p (length l) 4 compare)
  (begin0 (for/list ([i (in-range (length l))]) (ptr-ref p _int32 i)) (free p)))

(define work (make-hasheq))   ; what a thread did -> how often
(define wrong '())
(define (did! what) (hash-update! work what add1 0))
(define (wrong! what) (set! wrong (cons what wrong)))
(define (keep-doing what every f)
  (thread (lambda ()
            (let loop ()
              (sleep every)
              (when (in-atomic-mode?) (wrong! (list what "ran in atomic mode")))
              (f)
              (did! what)
              (loop)))))
(define (numbers) (build-list 12 (lambda (_) (random 1000))))
(define (with-others thunk)
  (hash-clear! work)
  (define others
    (list (keep-doing 'sleep 0.005 void)
          (keep-doing 'collect 0.02 (lambda () (collect-garbage 'minor)))
          (keep-doing 'collect-all 0.3 collect-garbage)
          (keep-doing 'raise 0.004 (lambda () (with-handlers ([symbol? void]) (raise 'on-purpose))))
          (keep-doing 'called-back 0.003 (lambda ()
                                           (define l (numbers))
                                           (unless (equal? (c-sort l give-turns) (sort l <)) (wrong! 'unsorted))))))
  (thunk)
  (for-each kill-thread others))


(define (check-survived count)
  (check-true (>= count yields) (format "~a yields" count))
  (check-equal? wrong '())
  (for ([what '(sleep collect raise called-back)])
    (check-true (positive? (hash-ref work what 0)) (format "~a went on meanwhile" what)))
  (check-false (in-atomic-mode?))
  (check-false (turns-open?))
  (eprintf "turns: ~a yields; meanwhile ~a\n" count (sort (hash->list work) symbol<? #:key car)))

;; ---- under a C function that calls back ------------------------------------------------------------
(test-case "600 yields under qsort"
  (define n 0)
  (with-others
   (lambda ()
     (let loop ()
       (when (< n yields)
         (define l (numbers))
         (check-equal? (call-dispatching (lambda () (c-sort l (lambda () (set! n (add1 n)) (give-turns)))))
                       (sort l <))
         (loop)))))
  (check-survived n))

;; ---- under the OS's own loop ------------------------------------------------------------------------
;; (start tick!) has the OS call tick! every few milliseconds from its loop; answers (values turn! stop!),
;; turn! running that loop for a moment
(define (start-cocoa tick!)
  (define cf (ffi-lib "/System/Library/Frameworks/CoreFoundation.framework/CoreFoundation"))
  (define-syntax-rule (from-cf name type) (define name (get-ffi-obj 'name cf type)))
  (from-cf kCFRunLoopDefaultMode _pointer)
  (from-cf CFRunLoopGetCurrent (_fun -> _pointer))
  (from-cf CFAbsoluteTimeGetCurrent (_fun -> _double))
  (from-cf CFRunLoopRunInMode (_fun _pointer _double _stdbool -> _int32))
  (from-cf CFRunLoopTimerCreate (_fun _pointer _double _double _ulong _long _fpointer _pointer -> _pointer))
  (from-cf CFRunLoopAddTimer (_fun _pointer _pointer _pointer -> _void))
  (from-cf CFRunLoopTimerInvalidate (_fun _pointer -> _void))
  (from-cf CFRelease (_fun _pointer -> _void))
  (define proc (foreign-callback (lambda (timer info) (tick!)) (callback-type (_fun #:atomic? #t _pointer _pointer -> _void) (void))))
  (define timer (CFRunLoopTimerCreate #f (CFAbsoluteTimeGetCurrent) 0.005 0 0 proc #f))
  (CFRunLoopAddTimer (CFRunLoopGetCurrent) timer kCFRunLoopDefaultMode)
  (values (lambda () (CFRunLoopRunInMode kCFRunLoopDefaultMode 0.2 #f))
          (lambda () (CFRunLoopTimerInvalidate timer) (CFRelease timer) (void/reference-sink proc))))

(define (start-windows tick!)
  (define user32 (ffi-lib "user32"))
  (define-syntax-rule (from-user32 name type) (define name (get-ffi-obj 'name user32 type)))
  (from-user32 SetTimer (_fun _pointer _uintptr _uint32 _fpointer -> _uintptr))
  (from-user32 KillTimer (_fun _pointer _uintptr -> _int))
  (from-user32 GetMessageW (_fun _pointer _pointer _uint32 _uint32 -> _int))
  (from-user32 DispatchMessageW (_fun _pointer -> _intptr))
  (define proc (foreign-callback (lambda (hwnd msg id time) (tick!))
                                 (callback-type (_fun #:atomic? #t _pointer _uint32 _uintptr _uint32 -> _void) (void))))
  (define id (SetTimer #f 0 10 proc))
  (define msg (malloc 64 'raw))   ; a MSG is 48 bytes
  (values (lambda () (GetMessageW msg #f 0 0) (DispatchMessageW msg))
          (lambda () (KillTimer #f id) (free msg) (void/reference-sink proc))))

(define (start-glib tick!)
  (define glib (ffi-lib "libglib-2.0" '("0" #f)))
  (define g_timeout_add (get-ffi-obj 'g_timeout_add glib (_fun _uint32 _fpointer _pointer -> _uint32)))
  (define g_source_remove (get-ffi-obj 'g_source_remove glib (_fun _uint32 -> _int)))
  (define g_main_context_iteration (get-ffi-obj 'g_main_context_iteration glib (_fun _pointer _int -> _int)))
  (define proc (foreign-callback (lambda (data) (tick!) 1) (callback-type (_fun #:atomic? #t _pointer -> _int) 1)))
  (define id (g_timeout_add 5 proc #f))
  (values (lambda () (g_main_context_iteration #f 1))
          (lambda () (g_source_remove id) (void/reference-sink proc))))

(test-case "600 yields under the OS's own loop"
  (define n 0)
  (define-values (turn! stop!)
    ((case (system-type 'os) [(macosx) start-cocoa] [(windows) start-windows] [else start-glib])
     (lambda () (set! n (add1 n)) (give-turns))))
  (with-others (lambda () (let loop () (when (< n yields) (call-dispatching turn!) (loop)))))
  (stop!)
  (check-survived n))
