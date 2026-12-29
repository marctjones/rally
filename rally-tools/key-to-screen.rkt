#lang racket/base
;; From a typed letter to its pixels on the screen, on X11 (rally #677): the key comes from the X server, as a keyboard's does, and the time
;; ends when the pixels of the window's top strip change. So the system's own way with a key and with a frame is in it, which
;; rally-tools/editor-bench.rkt leaves out. A desktop's compositor would add its time.
;;
;;   xvfb-run -a racket rally-tools/key-to-screen.rkt [--keys n] [--size bytes] [PROGRAM ARGUMENT ...]
;;
;; Without a program it is the notepad of rally-demo with a text of --size bytes, 390000 at first. Prints milliseconds.
(require "../rally/platform/private/system-library.rkt" ffi/unsafe racket/cmdline racket/file racket/list racket/port racket/runtime-path racket/system compiler/find-exe)
(define-runtime-path notepad "../rally-demo/apps/notepad.rkt")
(define keys 100) (define size 390000)
(define program
  (command-line #:once-each [("--keys") n "how many letters" (set! keys (string->number n))]
                [("--size") n "bytes of the notepad's text" (set! size (string->number n))]
                #:args command command))

(define X (system-library "libX11" '("6" #f))) (define XTst (system-library "libXtst" '("6" #f)))
(define-syntax-rule (define-x (name lib) type) (define name (get-ffi-obj 'name lib type)))
(define-x (XOpenDisplay X) (_fun _pointer -> _pointer))
(define-x (XDefaultRootWindow X) (_fun _pointer -> _ulong))
(define-x (XKeysymToKeycode X) (_fun _pointer _ulong -> _ubyte))
(define-x (XSetInputFocus X) (_fun _pointer _ulong _int _ulong -> _int))
(define-x (XSync X) (_fun _pointer _bool -> _int))
(define-x (XGetImage X) (_fun _pointer _ulong _int _int _uint _uint _ulong _int -> _pointer))
(define-x (XDestroyImage X) (_fun _pointer -> _int))
(define-x (XTestFakeKeyEvent XTst) (_fun _pointer _uint _bool _ulong -> _int))
(define-cstruct _image ([w _int] [h _int] [xoffset _int] [format _int] [data _pointer] [order _int] [unit _int] [bit-order _int] [pad _int] [depth _int] [line _int]))

(define display (XOpenDisplay #f))
(define root (XDefaultRootWindow display))
(define-values (wide high) (values 1000 160))
;; the pixels of the top strip as the screen has them
(define (strip)
  (define i (XGetImage display root 0 0 wide high #xFFFFFFFF 2))
  (define s (cast i _pointer _image-pointer))
  (define bs (make-bytes (* (image-line s) high)))
  (memcpy bs (image-data s) (bytes-length bs))
  (XDestroyImage i)
  bs)
(define (press! code) (for ([down? '(#t #f)]) (XTestFakeKeyEvent display code down? 0)) (void (XSync display #f)))
;; a folder of its own for what a program keeps, or the next run is asked whether to recover the text of this one
(define folder (make-temporary-directory "key-to-screen~a"))
(for ([name '("XDG_STATE_HOME" "XDG_DATA_HOME" "XDG_CONFIG_HOME" "XDG_CACHE_HOME")]) (putenv name (path->string folder)))
(define text (build-path folder "text.txt"))
(call-with-output-file text #:exists 'truncate
  (lambda (out) (for ([i (in-range (quotient size 65))]) (write-string "The tenant shall keep the premises in good repair and order now.\n" out))))
(define command (if (null? program) (list (path->string (find-exe)) (path->string notepad) (path->string text)) program))
(define-values (process _out _in _err)
  (apply subprocess (current-output-port) #f (current-error-port) (find-executable-path (car command)) (cdr command)))
(define (window-id)
  (define found (let ([o (open-output-string)]) (parameterize ([current-output-port o] [current-error-port (open-output-nowhere)]) (system* (find-executable-path "xdotool") "search" "--onlyvisible" "--name" ".")) (get-output-string o)))
  (define ids (filter values (map string->number (regexp-split #rx"\n" found))))
  (and (pair? ids) (last ids)))
(let loop () (unless (window-id) (sleep 0.2) (loop)))
(sleep 3)
(void (system* (find-executable-path "xdotool") "windowmove" (number->string (window-id)) "0" "0"))
(void (XSetInputFocus display (window-id) 1 0) (XSync display #f))
(sleep 1)
(define codes (for/list ([c "etaoin"]) (XKeysymToKeycode display (char->integer c))))
(define times
  (for/list ([i (in-range (+ keys 10))])
    (sleep (+ 0.12 (* 0.05 (random))))
    (define before (strip))
    (define t0 (current-inexact-monotonic-milliseconds))
    (press! (list-ref codes (modulo i 6)))
    (let loop ()
      (define now (strip))
      (define ms (- (current-inexact-monotonic-milliseconds) t0))
      (cond [(not (equal? now before)) ms] [(> ms 1000) +nan.0] [else (loop)]))))
(subprocess-kill process #t)
(subprocess-wait process)
(delete-directory/files folder)
(when (andmap (lambda (t) (not (= t t))) times) (error 'key-to-screen "no letter changed the top of the screen: the window has no focus, or something covers it"))
(define seen (sort (filter (lambda (t) (= t t)) (drop times 10)) <))
(define (at part) (/ (round (* 10 (list-ref seen (min (sub1 (length seen)) (exact-floor* (* part (length seen))))))) 10))
(define (exact-floor* x) (inexact->exact (floor x)))
(printf "~a of ~a letters seen; median ~a ms, a tenth under ~a, nine tenths under ~a, longest ~a\n" (length seen) keys (at 1/2) (at 1/10) (at 9/10) (at 1))
(exit)
