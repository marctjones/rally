#lang racket/base
;; TRIAL: racket bench.rkt ours|sharp [text] [memory] [gpu] [scroll]    a line for each figure: name, median, 95th of 100, unit
;; Both sides draw the same operations; look.rkt shows that they come out alike. compare.sh runs the two in turn.
(require racket/list racket/runtime-path racket/string "scenes.rkt" "../../private/drawing-backend.rkt" "../../private/metal.rkt" "../../private/shaped-text.rkt"
         (rename-in ffi/unsafe [-> f:->]) ffi/vector "../../skia/paint.rkt" "../../skia/library.rkt")
(define-runtime-path here ".")
(define args (map string->symbol (vector->list (current-command-line-arguments))))
(define who (car args)) (define ours? (eq? who 'ours))
(define parts (if (null? (cdr args)) '(text memory gpu scroll) (cdr args)))
(void (use! who))
(define b (backend))
(define-syntax-rule (sharp name) (dynamic-require (build-path here "backend.rkt") 'name))
(define-syntax-rule (ffi name) (dynamic-require (build-path here "ffi.rkt") 'name))

(define (at xs part) (list-ref xs (min (sub1 (length xs)) (inexact->exact (floor (* part (length xs)))))))
(define (say name ts [unit "ms"]) (define s (sort ts <)) (printf "~a\t~a\t~a\t~a\n" name (real->decimal-string (at s 0.5) 3) (real->decimal-string (at s 0.95) 3) unit) (flush-output))
(define (times warm n thunk)
  (for ([i warm]) (thunk i))
  (collect-garbage)
  (for/list ([i n]) (define t (current-inexact-milliseconds)) (thunk (+ warm i)) (- (current-inexact-milliseconds) t)))

;; ---- laying text out. Each text is new, so that no cache answers; a figure is microseconds for one -----------
(define (text-figures)
  (define shape (drawing-backend-shape b))
  (define k 0)
  (define (per name each make width [after void])
    (define (batch) (for/list ([i each]) (set! k (add1 k)) (make k)))
    (define (go rs) (for ([r (in-list rs)]) (define-values (rtl? lines h) (shape r width 'auto 0)) (after lines)))
    (go (batch)) (go (batch))
    (say name (for/list ([_ 21]) (define rs (batch)) (collect-garbage 'minor) (define t (current-inexact-milliseconds)) (go rs) (/ (* 1000 (- (current-inexact-milliseconds) t)) each)) "us"))
  (define f (inter 14))
  (define (label i) (list (styled-run (format "Save item ~a" i) f "black")))
  (per "text: a new label" 1000 label #f)
  (per "text: a new label, with its caret places" 1000 label #f (lambda (ls) (layout-line-clusters (car ls))))
  (per "text: a new paragraph of 90 words, wrapped" 50 (lambda (i) (car (paras 1 (* 31 i)))) 560)
  (per "text: a new paragraph in mixed scripts, wrapped" 50 mixed-runs 560)
  (define same (list (label 0)))
  (per "text: the same label again" 1000 (lambda (i) (car same)) #f))

;; ---- frames in memory ---------------------------------------------------------------------------------------
(define drawn '(plain mixed cards glass kit controls effects right-to-left))
(define ready (make-hasheq))
(define (ops-of name) (hash-ref! ready name (lambda () (scene name))))
(define (memory-figures)
  (for ([name drawn])
    (define ops (ops-of name))
    (define f ((drawing-backend-make-frame b) (* W SCALE) (* H SCALE) SCALE #f '()))
    (define paint (drawing-backend-paint b))
    (say (format "memory: ~a" name) (times 10 60 (lambda (i) (paint f ops '()))))
    (cond
      [ours? (say (format "racket: ~a" name) (times 20 200 (lambda (i) (define ws (make-words)) (put-list! ws ops))))]
      [else
       (define none ((ffi sk_nodraw_canvas_new) (* W SCALE) (* H SCALE)))
       (define play (sharp play-list))
       (say (format "racket: ~a" name) (times 20 200 (lambda (i) (play none ops SCALE #:gpu? #t))))
       (when (ffi counting?) ((ffi calls-made)) (play none ops SCALE #:gpu? #t) (printf "calls: ~a\t~a\n" name ((ffi calls-made))))
       (unless (eq? name 'glass)
         (define p ((sharp record) ops W H))
         (define c ((ffi sk_surface_get_canvas) (car (frame-own f))))
         (say (format "memory, recorded: ~a" name) (times 10 60 (lambda (i) ((sharp paint-picture) c p SCALE)))))])))

;; ---- frames on the GPU, off screen: each is waited for --------------------------------------------------------
(define-runtime-path built "../../native/rally-skia/target/release/librally_skia.dylib")
(define gpu-paint (and ours? (get-ffi-obj "rs_gpu_paint" (ffi-lib built) (_fun _pointer _int _int _double _f64vector _size _pointer _size _int f:-> _size))))
(define wide (* W SCALE)) (define high (* H SCALE))
(define (open-gpu)
  (define m (metal))
  (unless (if ours? (rs-gpu-open (car m) (cdr m)) ((sharp open-metal!) (car m) (cdr m))) (error 'bench "no GPU"))
  (make-texture wide high))
(define (gpu-frame texture)
  (if ours?
      (lambda (ops) (define ws (make-words)) (put-list! ws ops) (unless (zero? (gpu-paint texture wide high 2.0 (words-data ws) (words-count ws) #f 0 1)) (error 'gpu "~a" (rs-problem))))
      (let ([on (sharp paint-texture!)] [play (sharp play-list)]) (lambda (ops) (on texture wide high (lambda (c) (play c ops SCALE #:gpu? #t)) #t)))))
(define (gpu-figures)
  (define texture (open-gpu)) (define frame! (gpu-frame texture))
  (for ([name drawn])
    (define ops (ops-of name))
    (say (format "gpu: ~a" name) (times 20 120 (lambda (i) (frame! ops))))
    (unless (or ours? (eq? name 'glass))
      (define p ((sharp record) ops W H))
      (say (format "gpu, recorded: ~a" name) (times 20 120 (lambda (i) ((sharp paint-texture!) texture wide high (lambda (c) ((sharp paint-picture) c p SCALE)) #t)))))))

;; ---- scrolling a list by 23 units a frame: a new row to lay out in almost every one ----------------------------
(define (scroll-figures)
  (define f ((drawing-backend-make-frame b) wide high SCALE #f '()))
  (define paint (drawing-backend-paint b))
  (say "memory: scrolling" (times 30 300 (lambda (i) (paint f (scroll-ops (* 23 i)) '()))))
  (define texture (open-gpu)) (define frame! (gpu-frame texture))
  (say "gpu: scrolling" (times 30 300 (lambda (i) (frame! (scroll-ops (+ 100000 (* 23 i))))))))

(for ([p parts]) (case p [(text) (text-figures)] [(memory) (memory-figures)] [(gpu) (gpu-figures)] [(scroll) (scroll-figures)]))
