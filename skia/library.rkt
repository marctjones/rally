#lang racket/base
;; The library rally-skia (native/rally-skia, whose README says what each function takes) from Racket (layer 0), and nothing
;; else: text.rkt, paint.rkt and backend.rkt give it Rally's values. Requiring this looks for the library, so
;; private/current-backend.rkt does it only when Skia is asked for.
;;
;;   library-problem     #f, or why the functions here cannot be called, as a string
;;   rs-...              the functions. One that could not do its work raises, with the library's own reason
;;
;; It is looked for at RALLY_SKIA_LIB when that is set; else where cargo builds it, and then among Racket's own libraries,
;; where a package can put it. raco exe carries it along when it has been built here, as it does rally-accesskit
;; (host/native/accesskit.rkt says how).
(require (for-syntax racket/base) racket/contract/base racket/runtime-path (rename-in ffi/unsafe [-> f:->]) ffi/unsafe/atomic ffi/vector)
(provide
 (contract-out [library-problem (or/c #f string?)])
 rs-font rs-families rs-shape rs-lines rs-clusters rs-forget rs-image rs-decode rs-encode rs-paint rs-pdf)

(define-runtime-path-list built #:runtime?-id running?
  (let ([file (string-append "../native/rally-skia/target/release/" (if (eq? (system-type 'os) 'windows) "" "lib") "rally_skia"
                             (bytes->string/utf-8 (system-type 'so-suffix)))])
    (define (there?)
      (define here (variable-reference->module-source (#%variable-reference)))
      (and (path? here) (let-values ([(folder name dir?) (split-path here)]) (file-exists? (build-path folder file)))))
    (if (or running? (there?)) (list file) '())))
(define-runtime-path installed (list 'so (if (eq? (system-type 'os) 'windows) "rally_skia" "librally_skia")))
(define given (getenv "RALLY_SKIA_LIB"))
(define lib (for/or ([l (in-list (if given (list given) (list (car built) installed)))]) (ffi-lib l #:fail (lambda () #f))))

(define missing '())
(define (find name type)
  (and lib (get-ffi-obj name lib type (lambda () (set! missing (cons name missing)) #f))))

;; The bytes a function keeps for its caller go with its thread's next call, so they are copied before another can run.
(define (copied p n)
  (define b (make-bytes n))
  (memcpy b p n)
  b)
(define-syntax-rule (define-keeping (id arg ...) f) (define (id arg ...) (call-as-atomic (lambda () (f arg ...)))))

(define error-text (find "rs_error" (_fun (p : (_ptr o _pointer)) f:-> (n : _size) f:-> (bytes->string/utf-8 (copied p n) #\?))))
(define (fail who) (error 'skia "~a: ~a" who (error-text)))
(define-syntax-rule (or-fail who e) (or (let ([v e]) (and (not (eqv? v 0)) v)) (fail who)))

(define font (find "rs_font" (_fun (b : _bytes) (_size = (bytes-length b)) (f : _bytes) (_size = (bytes-length f)) f:-> _int)))
(define (rs-font bytes family) (= 1 (font bytes family)))
(define families (find "rs_families" (_fun (p : (_ptr o _pointer)) f:-> (n : _size) f:-> (copied p n))))
(define-keeping (rs-families) families)

(define shape (find "rs_shape" (_fun (t : _bytes) (_size = (bytes-length t)) _f64vector _size (f : _bytes) (_size = (bytes-length f))
                                     _double _int (o : _f64vector) (_size = (f64vector-length o)) f:-> _uint32)))
;; runs: their words, and how many runs there are; width: -1.0 for none; direction: 0, 1 or -1. The lines are put in out
(define (rs-shape text runs n families width direction out) (or-fail "shape" (shape text runs n families width direction out)))
(define rs-lines (find "rs_lines" (_fun _uint32 (o : _f64vector) (_size = (f64vector-length o)) f:-> _size)))
(define rs-clusters (find "rs_clusters" (_fun _uint32 (o : _f64vector) (_size = (f64vector-length o)) f:-> _size)))
(define rs-forget (find "rs_forget" (_fun _uint32 f:-> _void)))

(define image (find "rs_image" (_fun _bytes _int _int _size f:-> _uint32)))
(define (rs-image stored wide high) (or-fail "image" (image stored wide high (* 4 wide))))
;; -> wide, high and the pixels, the last empty when it cannot read them
(define decode (find "rs_decode" (_fun (b : _bytes) (_size = (bytes-length b)) (size : (_vector o _int 2)) (p : (_ptr o _pointer))
                                       f:-> (n : _size) f:-> (values (vector-ref size 0) (vector-ref size 1) (copied p n)))))
(define-keeping (rs-decode bytes) decode)
(define encode (find "rs_encode" (_fun _bytes _int _int _size _int (p : (_ptr o _pointer)) f:-> (n : _size) f:-> (copied p n))))
(define-keeping (rs-encode* stored wide high row jpeg) encode)
(define (some-or-fail who bs) (if (equal? bs #"") (fail who) bs))
(define (rs-encode stored wide high jpeg?) (some-or-fail "write a picture" (rs-encode* stored wide high (* 4 wide) (if jpeg? 1 0))))

;; words: the list; n: how many of them count
(define paint (find "rs_paint" (_fun _pointer _int _int _size _double _f64vector _size (_pointer = #f) (_size = 0) f:-> _size)))
(define (rs-paint pointer wide high stride scale words n)
  (define bad (paint pointer wide high stride scale words n))
  (unless (zero? bad) (error 'skia "paint: the display list could not be read at word ~a" (sub1 bad))))
(define pdf (find "rs_pdf" (_fun (ps : _f64vector) (_size = (quotient (f64vector-length ps) 3)) _f64vector _size (t : _bytes) (_size = (bytes-length t))
                                 (p : (_ptr o _pointer)) f:-> (n : _size) f:-> (copied p n))))
(define-keeping (rs-pdf* pages words n title) pdf)
(define (rs-pdf pages words n title) (some-or-fail "write a PDF" (rs-pdf* pages words n title)))

(define library-problem
  (cond
    [(not lib)
     (if given
         (format "there is no library that can be loaded at ~a (RALLY_SKIA_LIB)" given)
         "its library is not installed; to build it, run `cargo build --release` in native/rally-skia")]
    [(pair? missing) (format "its library is another version, without ~a; build native/rally-skia again" (car missing))]
    [else #f]))
