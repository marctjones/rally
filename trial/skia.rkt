#lang racket/base
;; TRIAL: rally-skia from Racket: a text shaper, and the encoder of a display list into one buffer of f64 words.
(require ffi/unsafe ffi/vector racket/class racket/draw racket/runtime-path racket/flonum racket/unsafe/ops
         "../gfx.rkt" (submod "../gfx.rkt" recording) "../paint.rkt" "../color.rkt" "../text-layout.rkt")
(provide (all-defined-out))
(define-runtime-path lib-file "../native/rally-skia/target/release/librally_skia.dylib")
(define lib (ffi-lib (or (getenv "RALLY_SKIA_LIB") lib-file)))
(define-syntax-rule (defrs name type) (define name (get-ffi-obj 'name lib type)))
(defrs rs_font (_fun (b : _bytes) (_size = (bytes-length b)) (f : _bytes) (_size = (bytes-length f)) -> _int))
(defrs rs_shape (_fun _bytes _size _f64vector _size _bytes _size _double _int _f64vector _size -> _uint32))
(defrs rs_clusters (_fun _uint32 _f64vector _size -> _size))
(defrs rs_forget (_fun _uint32 -> _void))
(defrs rs_image (_fun _bytes _int _int _size -> _uint32))
(defrs rs_paint (_fun _pointer _int _int _size _double _f64vector _size _f64vector _size -> _size))
(define rs_paint_gpu (get-ffi-obj 'rs_paint_gpu lib (_fun _int _int _double _f64vector _size _pointer -> _size) (lambda () #f)))
(defrs rs_pdf (_fun _double _double _f64vector _size (p : (_ptr o _pointer)) -> (n : _size) -> (let ([b (make-bytes n)]) (memcpy b p n) b)))

;; ---- the buffer: f64 words, grown by doubling --------------------------------------------------
(define buf (make-f64vector 65536))
(define room 65536)
(define at 0)
(define (put! v)
  (when (eq? at room)
    (define bigger (make-f64vector (* 2 room)))
    (memcpy (f64vector->cpointer bigger) (f64vector->cpointer buf) (* 8 room))
    (set! buf bigger) (set! room (* 2 room)))
  (unsafe-f64vector-set! buf at (if (flonum? v) v (real->double-flonum v)))
  (set! at (unsafe-fx+ at 1)))
(define-syntax-rule (put!* v ...) (begin (put! v) ...))

(define (argb v)
  (define c (if (string? v) (parse-color v) v))
  (define a (send c alpha))
  (+ (* 16777216 (if (= a 1) 255 (inexact->exact (round (* 255 a))))) (* 65536 (send c red)) (* 256 (send c green)) (send c blue)))
(define argbs (make-weak-hasheq))
(define (ink c) (or (hash-ref argbs c #f) (let ([v (->fl (argb c))]) (hash-set! argbs c v) v)))
(define (stops! p) (put! (length (gradient-stops p))) (for ([s (in-list (gradient-stops p))]) (put!* (car s) (ink (cdr s)))))
(define (paint! p x y w h)
  (cond
    [(linear-gradient? p)
     (define from (linear-gradient-from p))
     (define-values (x0 dx) (case from [(left top-left bottom-left) (values x w)] [(right top-right bottom-right) (values (+ x w) (- w))] [else (values x 0)]))
     (define-values (y0 dy) (case from [(top top-left top-right) (values y h)] [(bottom bottom-left bottom-right) (values (+ y h) (- h))] [else (values y 0)]))
     (define across (sqrt (+ (* dx dx) (* dy dy))))
     (define part (if (and (linear-gradient-length p) (> across 0)) (/ (linear-gradient-length p) across) 1))
     (put!* 1 x0 y0 (+ x0 (* part dx)) (+ y0 (* part dy))) (stops! p)]
    [(gradient? p)
     (put!* 2 (+ x (* w (car (radial-gradient-center p)))) (+ y (* h (cdr (radial-gradient-center p)))) (* (max w h) (radial-gradient-radius p))) (stops! p)]
    [else (put!* 0 (ink p))]))

(define pictures (make-weak-hasheq))
(define (picture img)
  (or (hash-ref pictures img #f)
      (let* ([s (send img get-backing-scale)]
             [w (inexact->exact (ceiling (* s (send img get-width))))] [h (inexact->exact (ceiling (* s (send img get-height))))]
             [b (make-bytes (* 4 w h))] [_ (send img get-argb-pixels 0 0 w h b #f #t #:unscaled? #t)]
             [o (make-bytes (* 4 w h))])
        (for ([i (in-range 0 (* 4 w h) 4)]) (for ([k 4]) (bytes-set! o (+ i k) (bytes-ref b (+ i (- 3 k))))))
        (define v (vector (rs_image o w h (* 4 w)) s))
        (hash-set! pictures img v) v)))
(define (image! img x y w h part)
  (define v (picture img)) (define s (vector-ref v 1))
  (put!* 13 (vector-ref v 0) x y w h (* s (car part)) (* s (cadr part)) (* s (caddr part)) (* s (cadddr part))))
(define (whole img) (list 0 0 (send img get-width) (send img get-height)))

;; path: what racket/draw says a path holds: (list closed-ones open-one)
(define (path! p)
  (define d (path-datum p))
  (define mark at) (put! 0)
  (define (one l)
    (for ([e (in-list l)] [i (in-naturals)])
      (cond [(pair? e) (put!* (if (zero? i) 0 1) (car e) (cdr e))]
            [(= 2 (vector-length e)) (put!* (if (zero? i) 0 1) (vector-ref e 0) (vector-ref e 1))]
            [else (put! 2) (for ([v (in-vector e)]) (put! v))])))
  (for ([l (in-list (car d))]) (one l) (put! 3))
  (one (cadr d))
  (f64vector-set! buf mark (->fl (- at mark 1))))

(define dummy (measure-gfx))
(define (encode! ops)
  (for ([op (in-list ops)])
    (define-syntax-rule (o i) (vector-ref op i))
    (case (o 0)
      [(fill-rect) (put! 1) (paint! (o 1) (o 2) (o 3) (o 4) (o 5)) (put!* (o 2) (o 3) (o 4) (o 5))]
      [(fill-rounded-rect) (put! 2) (paint! (o 1) (o 2) (o 3) (o 4) (o 5)) (put!* (o 2) (o 3) (o 4) (o 5) (o 6))]
      [(stroke-line) (put! 3) (paint! (o 1) 0 0 0 0) (put!* (o 2) (o 3) (o 4) (o 5) (o 6))]
      [(stroke-rect) (put! 4) (paint! (o 1) (o 3) (o 4) (o 5) (o 6)) (put!* (o 2) (o 3) (o 4) (o 5) (o 6))]
      [(stroke-rounded-rect) (put! 5) (paint! (o 1) (o 3) (o 4) (o 5) (o 6)) (put!* (o 2) (o 3) (o 4) (o 5) (o 6) (o 7))]
      [(fill-path) (put! 6) (paint! (o 1) 0 0 0 0) (put!* (o 3) (o 4)) (path! (o 2))]
      [(image) (define p (or (o 4) (whole (o 1)))) (define s (or (o 5) (cons (caddr p) (cadddr p)))) (image! (o 1) (o 2) (o 3) (car s) (cdr s) p)]
      [(image-scaled) (image! (o 1) (o 2) (o 3) (o 4) (o 5) (whole (o 1)))]
      [(smoothing) (put!* 15 (if (eq? (o 1) 'aligned) 0 1))]
      [(drawn) ((o 2) dummy)]                          ; Skia's shaper puts its own operation (below)
      [(shadow)
       (for ([s (in-list (reverse (o 1)))])
         (put!* 8 (ink (shadow-color s)) (shadow-x s) (shadow-y s) (shadow-blur s) (shadow-spread s) (o 2) (o 3) (o 4) (o 5) (o 6)))]
      [(clip) (put!* 9 (o 1) (o 2) (max 0 (o 3)) (max 0 (o 4))) (encode! (o 5)) (put! 12)]
      [(translate) (put!* 10 (o 1) (o 2)) (encode! (o 3)) (put! 12)]
      [(opacity) (put!* 11 (o 1) (o 2) (o 3) (o 4) (o 5)) (encode! (o 6)) (put! 12)]
      [else (error 'encode! "~e" op)])))
(define (encode ops) (set! at 0) (encode! ops) at)

;; ---- the shaper ----------------------------------------------------------------------------------
(define line-room 64)
(define out (make-f64vector (+ 1 (* 7 line-room))))
(define ex (make-will-executor))
(define (drain!) (when (will-try-execute ex) (drain!)))
(struct skia-text (id))
(define (weight-number w) (if (number? w) w (case w [(bold) 700] [(semibold) 600] [(medium) 500] [(light) 300] [else 400])))
(define faces (make-weak-hasheq))   ; font% -> (vector family-bytes size weight)
(define (face f)
  (or (hash-ref faces f #f)
      (let* ([n (or (send f get-face) ".AppleSystemUIFont")]
             ;; Pango takes sizes in points of its own; Rally's are pixels when size-in-pixels is set
             [v (vector (string->bytes/utf-8 n) (->fl* (send f get-size #t)) (->fl* (weight-number (send f get-weight))))])
        (hash-set! faces f v) v)))
(define (->fl* x) (real->double-flonum x))
(define (shape runs width direction indent one-ink?)
  (define n (length runs))
  (define info (make-f64vector (* 4 n)))
  (define bs (map (lambda (r) (string->bytes/utf-8 (styled-run-text r))) runs))
  (define fs (map (lambda (r) (face (styled-run-font r))) runs))
  (for ([b (in-list bs)] [f (in-list fs)] [i (in-range 0 (* 4 n) 4)])
    (f64vector-set! info i (->fl (bytes-length b)))
    (f64vector-set! info (+ i 1) (vector-ref f 1)) (f64vector-set! info (+ i 2) (vector-ref f 2))
    (f64vector-set! info (+ i 3) (->fl (bytes-length (vector-ref f 0)))))
  (define text (if (null? (cdr bs)) (car bs) (apply bytes-append bs)))
  (define fams (if (null? (cdr fs)) (vector-ref (car fs) 0) (apply bytes-append (map (lambda (f) (vector-ref f 0)) fs))))
  (define id (rs_shape text (bytes-length text) info n fams (bytes-length fams) (if width (->fl* width) -1.0) (if (eq? direction 'rtl) 1 0) out line-room))
  (define h (skia-text id))
  (will-register ex h (lambda (h) (rs_forget (skia-text-id h))))
  (define lines
    (for/list ([i (in-range (min line-room (inexact->exact (f64vector-ref out 0))))])
      (define-syntax-rule (v k) (f64vector-ref out (+ 1 (* 7 i) k)))
      (make-layout-line (fl->fx* (v 0)) (fl->fx* (v 1)) (v 2) (v 3) (v 4) (v 5) (v 6) (vector))))
  (values #f (if (null? lines) (list (make-layout-line 0 0 0 0 0 0 0 (vector))) lines) h))
(define (fl->fx* v) (inexact->exact (floor v)))
(define (draw g h line x y ink-of) (put!* 7 (skia-text-id h) (or line -1) x y (if ink-of (ink ink-of) 4278190080.0)))
(define skia-shaper (text-shaper 'skia shape draw))
