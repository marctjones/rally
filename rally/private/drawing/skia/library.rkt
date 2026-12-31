#lang racket/base
;; The library rally-skia (native/rally-skia, whose README says what each function takes) from Racket (layer 0), and nothing
;; else: text.rkt, paint.rkt and backend.rkt give it Rally's values. Requiring this looks for the library.
;;
;;   library-problem     #f, or why the functions here cannot be called, as a string
;;   library-file        the file that it is, or #f, for a program that is to use the same (windows/picture-worker.rkt)
;;   rs-...              the functions. One that could not do its work raises, with the library's own reason
;;   rs-gpu-...          on macOS only. These answer #f when the GPU could not do it, except for reading, which raises
;;   (rs-problem)        why the last call of this thread could not
;;
;; It is looked for at RALLY_SKIA_LIB when that is set; else where cargo builds it, and then among Racket's own libraries,
;; where a package can put it. raco exe carries it along when it has been built here, as it does rally-accesskit
;; (host/native/accesskit.rkt says how).
(require (for-syntax racket/base "../../../platform/private/native-set.rkt") "../../../platform/private/native-set.rkt" "../../../platform/private/built-file.rkt" racket/contract/base racket/runtime-path (rename-in ffi/unsafe [-> f:->]) ffi/unsafe/atomic ffi/vector)
(provide
 (contract-out [library-problem (or/c #f string?)] [library-file (or/c #f path?)])
 rs-font rs-families rs-shape rs-lines rs-clusters rs-caret rs-hit rs-range-rects rs-step rs-stops rs-breaks rs-forget rs-layer rs-image rs-photo rs-decode rs-encode rs-path-join rs-path-contains rs-path-along rs-paint rs-pdf rs-pdf-page rs-pdf-end rs-xps rs-xps-page rs-xps-end
 rs-gpu-open rs-gpu-paint rs-gpu-read rs-gpu-close rs-problem)

(define-built-file built
  (string-append "../../../../native/rally-skia/target/release/" (if (eq? (system-type 'os) 'windows) "" "lib") "rally_skia"
                 (bytes->string/utf-8 (system-type 'so-suffix))))
(module+ built (provide (rename-out [built built])))   ; for rally-tests/rally-carried-files-test.rkt
;; installed by a package, under the name of its set (rally/platform/private/native-set.rktd)
(define-runtime-path installed (list 'so (string-append (if (eq? (system-type 'os) 'windows) "" "lib") "rally_skia-" (native-set set))))
(define given (getenv "RALLY_SKIA_LIB"))
;; A name that is no complete path would be looked for in the folder the program runs in.
(define-values (lib library-file)
  (for/fold ([lib #f] [file #f]) ([l (in-list (if given (list given) (filter (lambda (p) (and p (complete-path? p))) (list built installed))))] #:break lib)
    (define found (ffi-lib l #:fail (lambda () #f)))
    (values found (and found (if (path? l) l (string->path l))))))

;; what a function that answers a count says when it could not do its work
(define could-not (sub1 (expt 2 (* 8 (ctype-sizeof _size)))))

(define missing '())
(define (find name type)
  (and lib (get-ffi-obj name lib type (lambda () (set! missing (cons name missing)) #f))))
(define (find-on-mac name type) (and (eq? (system-type 'os) 'macosx) (find name type)))
;; the number of the interface these definitions are for (native/rally-skia/src/lib.rs)
(define interface (native-set skia-interface))
(define its-interface (let ([f (find "rs_interface" (_fun f:-> _int))]) (and f (f))))

;; The bytes a function keeps for its caller go with its thread's next call, so they are copied before another can run.
(define (copied p n)
  (define b (make-bytes n))
  (memcpy b p n)
  b)
(define-syntax-rule (define-keeping (id arg ...) f) (define (id arg ...) (call-as-atomic (lambda () (f arg ...)))))

(define error-text* (find "rs_error" (_fun (p : (_ptr o _pointer)) f:-> (n : _size) f:-> (bytes->string/utf-8 (copied p n) #\?))))
(define-keeping (error-text) error-text*)
(define (rs-problem) (error-text))
(define (fail who) (error 'skia "~a: ~a" who (error-text)))
(define-syntax-rule (or-fail who e) (or (let ([v e]) (and (not (eqv? v 0)) v)) (fail who)))

(define font (find "rs_font" (_fun (b : _bytes) (_size = (bytes-length b)) (f : _bytes) (_size = (bytes-length f)) f:-> _int)))
(define (rs-font bytes family) (= 1 (font bytes family)))
(define families (find "rs_families" (_fun (p : (_ptr o _pointer)) f:-> (n : _size) f:-> (copied p n))))
(define-keeping (rs-families) families)

(define shape (find "rs_shape" (_fun (t : _bytes) (_size = (bytes-length t)) _f64vector _size (f : _bytes) (_size = (bytes-length f))
                                     _double _double _int _bool (o : _f64vector) (_size = (f64vector-length o)) f:-> _uint32)))
;; runs: their words, and how many runs there are; width: -1.0 for none; indent: the first line's; direction: 0, 1 or -1; justify?: whether
;; the lines that wrap fill the width. The lines are put in out
(define (rs-shape text runs n families width indent direction justify? out) (or-fail "shape" (shape text runs n families width indent direction justify? out)))
(define rs-lines (find "rs_lines" (_fun _uint32 (o : _f64vector) (_size = (f64vector-length o)) f:-> _size)))
(define rs-clusters (find "rs_clusters" (_fun _uint32 (o : _f64vector) (_size = (f64vector-length o)) f:-> _size)))
;; Where a caret can stand in a shaped paragraph, answered by the library (native/rally-skia/src/stops.rs). Positions are characters; an
;; affinity is 0 for before and 1 for after.
;; out gets x, top, height, the line's index, and 1.0 when the character the caret stands by reads from the right. -> 1, or 0
(define rs-caret (find "rs_caret" (_fun _uint32 _size _int _f64vector f:-> _int)))
;; out gets the position nearest x, y and its affinity. -> 1, or 0
(define rs-hit (find "rs_hit" (_fun _uint32 _double _double _f64vector f:-> _int)))
;; out gets the rectangles of a range, four words each. -> the words that takes, more than there was room for when they did not fit; or -1
(define rs-range-rects (find "rs_range_rects" (_fun _uint32 _size _size (o : _f64vector) (_size = (f64vector-length o)) f:-> _intptr)))
;; direction: 0 left, 1 right; n: which step that way, from 1. out gets the position and its affinity. -> 1 when it stepped, 0 when it stays, or -1
(define rs-step (find "rs_step" (_fun _uint32 _size _int _int _size _f64vector f:-> _int)))
;; the clusters cut by the characters a reader sees, as rs-clusters gives them
(define rs-stops (find "rs_stops" (_fun _uint32 (o : _f64vector) (_size = (f64vector-length o)) f:-> _size)))
;; kind: 0 words, 1 sentences, 2 lines, 3 characters as the reader sees them. out gets the boundaries, as characters, and for words each is
;; followed by 1 when a word ends there. -> how many boundaries there are, or -1
(define rs-breaks (find "rs_breaks" (_fun _int (t : _bytes) (_size = (bytes-length t)) (l : _bytes) (_size = (bytes-length l)) (o : _u32vector) (_size = (u32vector-length o)) f:-> _intptr)))
(define rs-forget (find "rs_forget" (_fun _uint32 f:-> _void)))

;; an id for a picture that is kept from frame to frame (operation 17)
(define rs-layer (find "rs_layer" (_fun f:-> _uint32)))

(define image (find "rs_image" (_fun _bytes _int _int _size f:-> _uint32)))
(define (rs-image stored wide high) (or-fail "image" (image stored wide high (* 4 wide))))
;; a JPEG file, for pages -> an id for its picture, or 0 when Skia reads no such one
(define rs-photo (find "rs_photo" (_fun (b : _bytes) (_size = (bytes-length b)) f:-> _uint32)))
;; most: how many pixels it may have. -> wide, high and the pixels, the last empty when there are more than that, with the size of the
;; picture, or when it cannot be read, with 0 and 0
(define decode (find "rs_decode" (_fun (b : _bytes) (_size = (bytes-length b)) _uint64 (size : (_vector o _int 2)) (p : (_ptr o _pointer))
                                       f:-> (n : _size) f:-> (values (vector-ref size 0) (vector-ref size 1) (copied p n)))))
(define-keeping (rs-decode bytes most) decode)
(define encode (find "rs_encode" (_fun _bytes _int _int _size _int (p : (_ptr o _pointer)) f:-> (n : _size) f:-> (copied p n))))
(define-keeping (rs-encode* stored wide high row jpeg) encode)
(define (some-or-fail who bs) (if (equal? bs #"") (fail who) bs))
(define (rs-encode stored wide high jpeg?) (some-or-fail "write a picture" (rs-encode* stored wide high (* 4 wide) (if jpeg? 1 0))))

;; paths, each as the words of its steps. how: 0 for what is in either, 1 in both, 2 in the first alone. -> the bytes of the words of one
(define path-join (find "rs_path_join" (_fun (a : _f64vector) (_size = (f64vector-length a)) (b : _f64vector) (_size = (f64vector-length b)) _int (p : (_ptr o _pointer))
                                             f:-> (n : _size) f:-> (and (not (= n could-not)) (copied p n)))))
(define-keeping (rs-path-join* a b how) path-join)
(define (rs-path-join a b how) (or (rs-path-join* a b how) (fail "join two paths")))
(define rs-path-contains (find "rs_path_contains" (_fun (a : _f64vector) (_size = (f64vector-length a)) _double _double f:-> (in : _int) f:-> (= in 1))))
;; -> how long it is, and x, y and the way it goes, dx and dy, at a distance
(define path-along (find "rs_path_along" (_fun (a : _f64vector) (_size = (f64vector-length a)) _double (at : (_f64vector o 4)) f:-> (long : _double) f:-> (cons long (f64vector->list at)))))
(define (rs-path-along a far)
  (define said (path-along a far))
  (if (negative? (car said)) (fail "measure a path") (apply values said)))

;; words: the list; n: how many of them count
(define paint (find "rs_paint" (_fun _pointer _int _int _size _double _f64vector _size (_pointer = #f) (_size = 0) f:-> _size)))
(define (rs-paint pointer wide high stride scale words n)
  (define bad (paint pointer wide high stride scale words n))
  (check-list-read bad))
(define (check-list-read bad)
  (unless (zero? bad) (error 'skia "paint: the display list could not be read at word ~a" (sub1 bad))))

;; A PDF, a page at a time: its id, and the bytes of its file that come with each page, which may be none, and with its end
(define pdf (find "rs_pdf" (_fun (t : _bytes) (_size = (bytes-length t)) f:-> _uint32)))
(define (rs-pdf told) (or-fail "start a PDF" (pdf told)))
(define pdf-page (find "rs_pdf_page" (_fun _uint32 _double _double _f64vector _size (p : (_ptr o _pointer)) (n : (_ptr o _size)) f:-> (ok : _int) f:-> (and (= ok 1) (copied p n)))))
(define-keeping (rs-pdf-page* id width height words n) pdf-page)
(define (rs-pdf-page id width height words n) (or (rs-pdf-page* id width height words n) (fail "write a page of a PDF")))
(define pdf-end (find "rs_pdf_end" (_fun _uint32 (p : (_ptr o _pointer)) f:-> (n : _size) f:-> (copied p n))))
(define-keeping (rs-pdf-end* id) pdf-end)
(define (rs-pdf-end id) (some-or-fail "end a PDF" (rs-pdf-end* id)))
;; An XPS document, a page at a time: its id, and the bytes of its file that come with each page and with its end
(define xps (find "rs_xps" (_fun f:-> _uint32)))
(define (rs-xps) (or-fail "start an XPS document" (xps)))
(define xps-page (find "rs_xps_page" (_fun _uint32 _double _double _f64vector _size (p : (_ptr o _pointer)) f:-> (n : _size) f:-> (copied p n))))
(define-keeping (rs-xps-page* id width height words n) xps-page)
(define (rs-xps-page id width height words n) (some-or-fail "write a page of an XPS document" (rs-xps-page* id width height words n)))
(define xps-end (find "rs_xps_end" (_fun _uint32 (t : _bytes) (_size = (bytes-length t)) (p : (_ptr o _pointer)) f:-> (n : _size) f:-> (copied p n))))
(define-keeping (rs-xps-end* id title) xps-end)
(define (rs-xps-end id title) (some-or-fail "end an XPS document" (rs-xps-end* id title)))

;; ---- the Mac's GPU ------------------------------------------------------------------------------------

(define gpu-open (find-on-mac "rs_gpu_open" (_fun _pointer _pointer f:-> _int)))
(define (rs-gpu-open device queue) (= 1 (gpu-open device queue)))
(define rs-gpu-close (find-on-mac "rs_gpu_close" (_fun f:-> _void)))
(define gpu-paint (find-on-mac "rs_gpu_paint" (_fun _pointer _int _int _double _f64vector _size (_pointer = #f) (_size = 0) (_int = 0) f:-> _size)))
;; texture: a MTLTexture. The work is with the queue when this returns, and may not be done
(define (rs-gpu-paint texture wide high scale words n)
  (define bad (gpu-paint texture wide high scale words n))
  (and (not (= bad could-not)) (begin (check-list-read bad) #t)))
(define gpu-read (find-on-mac "rs_gpu_read" (_fun _pointer _int _int _bytes _size f:-> _int)))
(define (rs-gpu-read texture wide high)
  (define stored (make-bytes (* 4 wide high)))
  (or-fail "read a frame" (gpu-read texture wide high stored (* 4 wide)))
  stored)

(define library-problem
  (cond
    [(not lib)
     (if given
         (format "there is no library that can be loaded at ~a (RALLY_SKIA_LIB)" given)
         "its library is not installed, or cannot be loaded here. The package rally-skia for this system brings it; to build it, run `cargo build --release` in native/rally-skia")]
    [(and its-interface (not (= its-interface interface)))
     (format "its library is another version, with interface ~a and not ~a; build native/rally-skia again" its-interface interface)]
    [(pair? missing) (format "its library is another version, without ~a; build native/rally-skia again" (car missing))]
    [else #f]))
