#lang racket/base
;; The drawing backend (drawing/drawing-backend.rkt) that is Skia, through the library in native/rally-skia (layer 0). A frame
;; is on the Mac's GPU when the host shows such frames and there is one to use (gpu.rkt), on the graphics card that another host offers (card.rkt),
;; and otherwise pixels in memory.
;;
;;   (open-skia)   -> the backend, or a string that says why there is none
(require racket/file racket/math racket/lazy-require racket/string (only-in ffi/unsafe malloc void/reference-sink) ffi/vector
         "../picture.rkt" (submod "../picture.rkt" stored) "../drawing-backend.rkt" "../page-structure.rkt" "../path.rkt" (only-in "../card.rkt" offered-card card-kind) "library.rkt" "paint.rkt" "text.rkt")
(lazy-require ["gpu.rkt" (make-gpu-frame paint-gpu-frame read-gpu-frame)] ["card.rkt" (make-card-frame paint-card-frame read-card-frame)])
;; So that `raco make` of a program compiles these too (#506). A submodule, since it is not loaded with the module: what is required for-label is.
(module compiled-too racket/base
  (require (for-label (only-in "gpu.rkt") (only-in "card.rkt"))))
(provide open-skia)

(define (families) (string-split (bytes->string/utf-8 (rs-families)) "\n"))
(define (add-font! path family) (rs-font (file->bytes path) (string->bytes/utf-8 family)))

(define most-there-can-be (sub1 (expt 2 64)))
(define (read-picture bs most)
  (define-values (wide high pixels) (rs-decode bs (if most (min most most-there-can-be) most-there-can-be)))
  (cond [(positive? (bytes-length pixels)) (stored->picture wide high 1 pixels)]
        [(positive? wide) (cons wide high)]
        [else #f]))
(define (write-picture p format)
  (rs-encode (picture-stored p) (picture-wide p) (picture-high p) (eq? format 'jpeg)))

;; A frame's pixels are Racket's memory, which stays in its place and goes when the frame's pointer does. It is clear, or white
;; when nothing can be seen through it. own: how many bytes that memory has, which may be more than the frame takes;
;; 0 for memory that the host gave.
(define (make-frame wide high scale transparent? kinds [old #f] [given #f])
  (or (and (memq 'metal kinds) (make-gpu-frame skia-backend wide high scale transparent?))
      (and (offered-card) (memq (card-kind (offered-card)) kinds) (make-card-frame skia-backend wide high scale transparent?))
      (let ([memory (and given (given))])
        (if memory
            (blank! (frame skia-backend wide high scale transparent? 'pixels (car memory) (cdr memory) 0))
            (make-pixel-frame wide high scale transparent? old)))))
(define (make-pixel-frame wide high scale transparent? old)
  (define stride (* 4 wide)) (define size (* stride high))
  (define there (if (and old (eq? (frame-backend old) skia-backend) (eq? (frame-kind old) 'pixels)) (frame-own old) 0))
  (define serves? (<= size there (* 2 size)))
  ;; one that follows another may be followed by a larger one, as when a window's edge is dragged
  (define room (cond [serves? there] [old (+ size (quotient size 8))] [else size]))
  (define pixels (if serves? (frame-pointer old) (malloc room 'atomic-interior)))
  (blank! (frame skia-backend wide high scale transparent? 'pixels pixels stride room)))
(define (blank! f)
  ;; by Skia: Racket's memset goes byte by byte, 45 ms for a window of 2880 x 1800 pixels, at each step of a resize
  (define ws (make-words))
  (put-blank! ws (frame-wide f) (frame-high f) (frame-transparent? f))
  (paint-pixels f ws 1)      ; in pixels, so that no edge is left out at a scale such as 1.75
  f)
(define (paint-pixels f ws scale)
  (rs-paint (frame-pointer f) (frame-wide f) (frame-high f) (frame-stride f) (real->double-flonum scale) (words-data ws) (words-count ws)))

(define (paint f ops clear)
  (define ws (make-words))
  (for ([r (in-list clear)]) (put-clear! ws r))
  (put-list! ws ops)
  (define painted?
    (cond
      [(eq? (frame-kind f) 'metal) (paint-gpu-frame f ws)]
      [(eq? (frame-kind f) 'pixels)
       (paint-pixels f ws (frame-scale f))
       #t]
      [else (paint-card-frame f ws)]))
  (void/reference-sink ops f)     ; the ids are good, and the pixels there, until now
  painted?)
(define (read-frame f)
  (case (frame-kind f)
    [(metal) (read-gpu-frame f)]
    [(pixels) (pixel-frame->picture f)]
    [else (read-card-frame f)]))

;; A document written a page at a time. write-page: id, width, height, words and their count -> the bytes that come next
(define ((page-writer id write-page [numbers #f] #:photos? [photos? #f]) p)
  (define ws (make-words numbers #:photos? photos?))
  (put-list! ws (pdf-page-ops p))
  (begin0 (write-page id (real->double-flonum (pdf-page-width p)) (real->double-flonum (pdf-page-height p)) (words-data ws) (words-count ws))
          (void/reference-sink p)))
(define (start-pdf info parts)
  (define structure (parts-numbered parts))
  (define id (rs-pdf (string->bytes/utf-8 (told info structure))))
  (define numbers (for/hasheq ([p (in-list structure)] [n (in-naturals 1)]) (values (car p) n)))
  (values (page-writer id rs-pdf-page (and (pair? structure) numbers) #:photos? #t) (lambda () (rs-pdf-end id))))
;; What a PDF is made with, as native/rally-skia/src/pdf.rs reads it: records of fields, the document's own first and then one for each part.
(define (told info structure)
  ;; the two bytes that end a field and a record, and line breaks, are in no name
  (define (record . fields) (string-append* (append (for/list ([f (in-list fields)]) (string-append (regexp-replace* #rx"[\u1-\u1F]+" f " ") "\u1F")) '("\u1E"))))
  (define (date d)
    (if d
        (string-join (map number->string (list (date-year d) (date-month d) (date-day d) (date-hour d) (date-minute d) (min 59 (date-second d)) (quotient (date-time-zone-offset d) 60))) " ")
        ""))
  (string-append*
   (record (document-info-title info) (document-info-author info) (document-info-subject info) (document-info-language info)
           (date (document-info-created info)) (date (document-info-modified info)))
   (for/list ([p+depth (in-list structure)])
     (define p (car p+depth))
     (record (number->string (cdr p+depth)) (symbol->string (part-kind p)) (or (part-alt p) "") (number->string (part-columns p)) (number->string (part-rows p))
             (case (part-scope p) [(column) "Column"] [(row) "Row"] [else ""])
             (if (and (part-empty? p) (memq (part-kind p) '(TD TH))) "Empty" "")))))
(define (start-xps)
  (define id (rs-xps))
  (values (page-writer id rs-xps-page) (lambda (title) (rs-xps-end id (string->bytes/utf-8 title)))))

;; ---- paths ---------------------------------------------------------------------------------------------

(define (join-paths p q how)
  (define steps (rs-path-join (path-words p) (path-words q) (case how [(union) 0] [(intersect) 1] [else 2])))
  (define (word i) (floating-point-bytes->real steps (system-big-endian?) (* 8 i) (* 8 (add1 i))))
  (define n (quotient (bytes-length steps) 8))
  (define evenodd? (and (> n 0) (= (word 0) 4.0)))
  (path #:rule (if evenodd? 'evenodd 'nonzero)
        (let loop ([i (if evenodd? 1 0)])
          (define (step name size) (cons (cons name (for/list ([k (in-range (add1 i) (+ i 1 size))]) (word k))) (loop (+ i 1 size))))
          (cond [(>= i n) '()]
                [else (case (exact-truncate (word i)) [(0) (step 'move 2)] [(1) (step 'line 2)] [(2) (step 'curve 6)] [else (step 'close 0)])]))))
(define (in-path? p x y) (rs-path-contains (path-words p) (real->double-flonum x) (real->double-flonum y)))
(define (along-path p far) (rs-path-along (path-words p) (real->double-flonum far)))

(define skia-backend
  (drawing-backend engine '(blur clear font-features system-font) families add-font! shape read-picture write-picture make-frame paint read-frame join-paths in-path? along-path start-pdf start-xps))
(define (open-skia) (or library-problem skia-backend))
