#lang racket/base
;; An experiment for #395, for one run on Windows and not for develop: which dialogs that open together make one fail.
;; Each round is a process of its own, as the first use of Windows' dialogs in a process may be what matters.
(require racket/runtime-path racket/system racket/port racket/list compiler/find-exe ffi/unsafe ffi/unsafe/os-async-channel)
(define-runtime-path dialogs "../host/win32/dialogs.rkt")
(define-runtime-path self "alerts-experiment.rkt")

(define rounds '((pair 12) (libraries-first 12) (one-then-pairs 2) (second-waits 12) (folder-and-alert 12) (alert-and-folder 12)))

(define (parent)
  (define end (+ (current-inexact-milliseconds) 250000))
  (for* ([r (in-list rounds)] [i (in-range (cadr r))] #:when (< (current-inexact-milliseconds) end))
    (define out (open-output-string))
    (define ok? (parameterize ([current-output-port out] [current-error-port out] [current-input-port (open-input-string "")])
                  (system* (find-exe) self (symbol->string (car r)))))
    (printf "EXP ~a ~a ~a: ~s\n" (car r) i (if ok? 'ok 'BAD) (get-output-string out))))

(define (child kind)
  (define (from name) (dynamic-require dialogs name))
  (define-values (alert-dialog file-dialog open-dialog! dialog-answer!)
    (values (from 'alert-dialog) (from 'file-dialog) (from 'open-dialog!) (from 'dialog-answer!)))
  (define user32 (ffi-lib "user32"))
  (define-syntax-rule (bind id type) (define id (get-ffi-obj 'id user32 type)))
  (bind FindWindowW (_fun _string/utf-16 _string/utf-16 -> _pointer))
  (bind IsWindowVisible (_fun _pointer -> _bool))
  (bind PostMessageW (_fun _pointer _uint32 _intptr _intptr -> _bool))
  (bind GetWindowThreadProcessId (_fun _pointer (_pointer = #f) -> _uint32))
  (bind GetGUIThreadInfo (_fun _uint32 _pointer -> _bool))
  (define log (make-log-receiver (current-logger) 'warning))
  (define (tell what) (printf "~a; " what))
  (define (tell-log) (let loop () (define m (sync/timeout 0 log)) (when m (tell (vector-ref m 1)) (loop))))
  (define info (malloc 72 'raw))
  (define (active? w)     ; its thread has an active window
    (memset info 0 72)
    (ptr-set! info _uint32 72)
    (and (GetGUIThreadInfo (GetWindowThreadProcessId w #f) info) (ptr-ref info _pointer 1) #t))

  (struct shown (d title closed command arg [done? #:mutable]))
  (define (alert title) (shown (alert-dialog #f "Question?" #f '("A" "B") #f title) title (make-os-async-channel) 1126 100 #f))
  (define (folder title) (shown (file-dialog #f 'folder title #f #f '() #f) title (make-os-async-channel) #x111 2 #f))
  (define (open! s) (open-dialog! (shown-d s) (lambda () (os-async-channel-put (shown-closed s) 'closed))))
  (define (window s) (let ([w (FindWindowW "#32770" (shown-title s))]) (and w (IsWindowVisible w) w)))
  (define (over? s) (or (shown-done? s) (and (sync/timeout 0 (shown-closed s)) (begin (set-shown-done?! s #t) #t))))
  (define (await s) (for/or ([_ 1000]) (or (over? s) (window s) (begin (sleep 0.01) #f))))
  (define (finish . ss)
    (for ([s ss]) (unless (await s) (tell (format "~a never came up" (shown-title s)))))
    (sleep 0.4)
    (for ([s ss])
      (for ([_ 50] #:break (over? s))
        (define w (window s))
        (when w (PostMessageW w (shown-command s) (shown-arg s) 0))
        (sleep 0.1))
      (tell (if (over? s) (format "~a ~s" (shown-title s) (dialog-answer! (shown-d s))) (format "~a STUCK" (shown-title s)))))
    (tell-log))
  (define (together a b) (open! a) (open! b) (finish a b))

  (case kind
    [(pair) (together (alert "E1") (alert "E2"))]
    [(libraries-first) (ffi-lib "dui70" #:fail void) (ffi-lib "duser" #:fail void) (together (alert "E1") (alert "E2"))]
    [(one-then-pairs)
     (define one (alert "E0"))
     (open! one) (finish one)
     (for ([i 15]) (together (alert (format "E~aa" i)) (alert (format "E~ab" i))))]
    [(second-waits)
     (define-values (a b) (values (alert "E1") (alert "E2")))
     (define t (current-inexact-milliseconds))
     (open! a)
     (let loop () (define w (window a)) (unless (or (over? a) (and w (active? w)) (> (- (current-inexact-milliseconds) t) 5000)) (sleep 0.001) (loop)))
     (tell (format "up after ~a ms" (round (- (current-inexact-milliseconds) t))))
     (open! b) (finish a b)]
    [(folder-and-alert) (together (folder "E1") (alert "E2"))]
    [(alert-and-folder) (together (alert "E1") (folder "E2"))]))

(module+ test (when (eq? (system-type) 'windows) (parent)))
(module+ main (child (string->symbol (vector-ref (current-command-line-arguments) 0))))
