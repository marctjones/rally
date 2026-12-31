#lang racket/base
;; The phones' native library (native/rally-phone, whose phone_host.h says what each function does), from Racket (layer 3; an experiment, #957).
;;
;;   (take-records!)      -> the events that wait, oldest first, each as its bytes; the readers below take one apart
;;   (known-state) (known-look)   the newest, as records of their own: `state` and `look`
;;   ph-...               the functions. None waits
;;
;; It is looked for at RALLY_PHONE_LIB when that is set, else by its name, where an app's own libraries are.
(require (rename-in ffi/unsafe [-> f:->]) ffi/unsafe/port racket/contract/base "../../base/geom.rkt")
(provide (contract-out [descriptor-evt (-> evt?)] [take-records! (-> (listof bytes?))] [known-state (-> state?)] [known-look (-> look?)]
                       [tell-text! (-> (or/c #f exact-positive-integer?) boolean? rect? void?)])
         (struct-out state) (struct-out look) u8 u16 u32 f32 f64 record->state span-text
         ph-frame-begin ph-present ph-request-frame ph-show-keyboard ph-take-back ph-life-done)

(define version 1)
(define name (or (getenv "RALLY_PHONE_LIB") "librally_phone"))
(define lib (ffi-lib name))
(define-syntax-rule (define-ph id c-name type) (define id (get-ffi-obj c-name lib type)))
(define-ph ph-version "ph_version" (_fun f:-> _uint32))
(unless (= (ph-version) version) (error 'rally "~a has version ~a of the phones' interface, and this Rally needs ~a" name (ph-version) version))
(define-ph ph-wait-descriptor "ph_wait_descriptor" (_fun f:-> _int))
(define-ph ph-take-events "ph_take_events" (_fun (b : _bytes) (_uint32 = (bytes-length b)) f:-> _int64))
(define-ph ph-state "ph_state" (_fun _bytes f:-> _void))
(define-ph ph-look "ph_look" (_fun _bytes f:-> _void))
(define-ph ph-text-state "ph_text_state" (_fun _bytes _pointer _pointer f:-> _void))
(define-ph ph-show-keyboard "ph_show_keyboard" (_fun _bool f:-> _void))
(define-ph ph-take-back "ph_take_back" (_fun _bool f:-> _void))
(define-ph ph-life-done "ph_life_done" (_fun f:-> _void))
(define-ph ph-request-frame "ph_request_frame" (_fun f:-> _void))
;; rects: as doubles, four each, or #f for all
(define-ph ph-present "ph_present" (_fun (rects n) :: ((and rects (apply f64s rects)) : _bytes) (n : _uint32) f:-> _void))
(define-ph frame-begin "ph_frame_begin" (_fun _uint32 _uint32 _bytes f:-> _pointer))

;; ---- structs as bytes, by the offsets that core.c asserts ----
(define (u8 b at) (bytes-ref b at))
(define (u16 b at) (integer-bytes->integer b #f #f at (+ at 2)))
(define (u32 b at) (integer-bytes->integer b #f #f at (+ at 4)))
(define (f32 b at) (floating-point-bytes->real b #f at (+ at 4)))
(define (f64 b at) (floating-point-bytes->real b #f at (+ at 8)))
(define (u32! b at v) (integer->integer-bytes v 4 #f #f b at))
(define (u64! b at v) (integer->integer-bytes v 8 #f #f b at))
(define (f64! b at v) (real->floating-point-bytes v 8 #f b at))
(define (f64s . vs)
  (define b (make-bytes (* 8 (length vs))))
  (for ([v (in-list vs)] [i (in-naturals)]) (f64! b (* 8 i) v))
  b)
;; the text of the span at `at` in a record whose own struct takes `after` bytes
(define (span-text b at after)
  (define from (+ after (u32 b at)))
  (bytes->string/utf-8 (subbytes b from (+ from (u32 b (+ at 4)))) #\?))

;; safe, gestures: (list left top right bottom)
(struct state (active? surface? w h scale safe keyboard gestures frame-ms) #:transparent)
(define (record->state b at)
  (define flags (u32 b (+ at 4)))
  (define (four from) (for/list ([i (in-range 4)]) (max 0.0 (f64 b (+ at from (* 8 i))))))
  (state (bitwise-bit-set? flags 0) (bitwise-bit-set? flags 1) (f64 b (+ at 16)) (f64 b (+ at 24)) (f64 b (+ at 32))
         (four 40) (max 0.0 (f64 b (+ at 104))) (four 72) (f64 b (+ at 120))))
(define (asked f size) (define b (make-bytes size 0)) (u32! b 0 size) (f b) b)
(define (known-state) (record->state (asked ph-state 136) 0))
(struct look (dark? high-contrast? reduced-motion? reduced-transparency? accent text-scale) #:transparent)
(define (known-look)
  (define b (asked ph-look 64))
  (define (flag at) (not (zero? (u32 b at))))
  (define accent (u32 b 24))
  (look (flag 4) (flag 8) (flag 12) (flag 16) (and (positive? accent) (bitwise-and accent #xFFFFFF)) (f64 b 32)))

;; field: the number of the field that has the focus, or #f; caret: where it is on the surface
(define revision 0)
(define (tell-text! field secret? caret)
  (cond
    [field
     (define b (make-bytes 144 0))
     (set! revision (add1 revision))
     (u32! b 0 144) (u32! b 4 field) (u64! b 8 revision)
     (u32! b 64 (if secret? 8 0))
     (for ([v (in-list (list (rect-x caret) (rect-y caret) (rect-w caret) (rect-h caret)))] [i (in-naturals)]) (f64! b (+ 80 (* 8 i)) v))
     (ph-text-state b #f #f)]
    [else (ph-text-state #f #f #f)]))

;; -> the memory, its stride and whether it holds the frame before; or #f #f #f without a surface
(define frame-out (make-bytes 16 0))
(define (ph-frame-begin wide high)
  (u32! frame-out 0 16)
  (define p (frame-begin wide high frame-out))
  (if p (values p (u32 frame-out 4) (= 1 (u32 frame-out 8))) (values #f #f #f)))

(define (descriptor-evt) (unsafe-fd->evt (ph-wait-descriptor) 'read #f))
(define room (make-bytes 65536))
(define (take-records!)
  (define n (ph-take-events room))
  (cond
    [(zero? n) '()]
    [(negative? n) (set! room (make-bytes (* 2 (- n)))) (take-records!)]
    [else
     (define records (let loop ([at 0]) (if (= at n) '() (let ([size (u32 room at)]) (cons (subbytes room at (+ at size)) (loop (+ at size)))))))
     (append records (take-records!))]))
