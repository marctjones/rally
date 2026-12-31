#lang racket/base
;; The library rally-skia (native/rally-skia, whose README says what each function takes) from Racket (layer 0), and nothing
;; else: text.rkt, paint.rkt and backend.rkt give it Rally's values. Requiring this looks for the library.
;;
;;   library-problem     #f, or why the functions here cannot be called, as a string
;;   library-file        the file that it is, or #f, for a program that is to use the same (windows/picture-worker.rkt)
;;   rs-...              the functions. One that could not do its work raises, with the library's own reason
;;   rs-gpu-...          on macOS only. These answer #f when the GPU could not do it, except for reading, which raises
;;   rs-card-...         on Linux, with OpenGL, and on Windows, with Direct3D. These answer #f when the card could not do it
;;   (rs-problem)        why the last call of this thread could not
;;
;; It is looked for at RALLY_SKIA_LIB when that is set; else where cargo builds it, and then among Racket's own libraries,
;; where a package can put it. raco exe carries it along when it has been built here, as it does rally-accesskit
;; (host/native/accesskit.rkt says how).
(require (for-syntax racket/base "../../../platform/private/native-set.rkt") "../../../platform/private/native-set.rkt" "../../../platform/private/built-file.rkt" racket/contract/base (only-in racket/list append-map) racket/runtime-path (rename-in ffi/unsafe [-> f:->]) ffi/unsafe/atomic ffi/vector)
(provide
 (contract-out [library-problem (or/c #f string?)] [library-file (or/c #f path?)])
 rs-font rs-families rs-shape rs-lines rs-clusters rs-forget rs-layer rs-image rs-photo rs-decode rs-encode rs-path-join rs-path-contains rs-path-along rs-paint rs-pdf rs-pdf-page rs-pdf-end rs-xps rs-xps-page rs-xps-end
 rs-gpu-open rs-gpu-paint rs-gpu-read rs-gpu-close rs-problem
 rs-card-open rs-card-name rs-card-frame rs-card-paint rs-card-read rs-card-show rs-card-shown rs-card-present rs-card-unpresent rs-card-forget rs-card-close rs-card-kept)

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

;; ---- the graphics card elsewhere. With OpenGL its context has to be current -----------------------------------

(define (find-on system name type) (and (eq? (system-type 'os*) system) (find name type)))
(define (find-off-mac name type) (and (memq (system-type 'os*) '(linux windows)) (find name type)))
(define card-open (find-off-mac "rs_card_open" (_fun _pointer _bool f:-> _int)))
(define (rs-card-open load any?) (= 1 (card-open load any?)))
(define card-name (find-off-mac "rs_card_name" (_fun (p : (_ptr o _pointer)) f:-> (n : _size) f:-> (copied p n))))
(define (rs-card-name) (call-as-atomic (lambda () (bytes->string/utf-8 (card-name) #\?))))
(define rs-card-frame (find-off-mac "rs_card_frame" (_fun _int _int f:-> _uint32)))   ; 0 when there is none
(define card-paint (find-off-mac "rs_card_paint" (_fun _uint32 _double _f64vector _size f:-> _size)))
(define (rs-card-paint id scale words n)
  (define bad (card-paint id scale words n))
  (and (not (= bad could-not)) (begin (check-list-read bad) #t)))
(define card-read (find-off-mac "rs_card_read" (_fun _uint32 _bytes _size f:-> _int)))
(define (rs-card-read id wide high)
  (define stored (make-bytes (* 4 wide high)))
  (and (= 1 (card-read id stored (* 4 wide))) stored))
(define card-show (find-on 'linux "rs_card_show" (_fun _uint32 _s32vector _size (out : (_vector o _uintptr 3)) f:-> (ok : _int) f:-> (and (= ok 1) out))))
(define (boxes rects) (list->s32vector (append-map vector->list rects)))
;; rects: #(left top right bottom), whole pixels. -> the texture, its fence, and what rs-card-shown takes, or three #f
(define (rs-card-show id rects)
  (define out (card-show id (boxes rects) (length rects)))
  (if out
      (values (vector-ref out 0) (cast (vector-ref out 1) _uintptr _pointer) (cast (vector-ref out 2) _uintptr _pointer))
      (values #f #f #f)))
(define rs-card-shown (find-on 'linux "rs_card_shown" _fpointer))    ; for the host to give to the system
;; window: an HWND
(define card-present (find-on 'windows "rs_card_present" (_fun _pointer _uint32 _s32vector _size f:-> _int)))
(define (rs-card-present window id rects) (= 1 (card-present window id (boxes rects) (length rects))))
(define rs-card-unpresent (find-on 'windows "rs_card_unpresent" (_fun _pointer f:-> _void)))
(define rs-card-forget (find-off-mac "rs_card_forget" (_fun _uint32 f:-> _void)))
(define rs-card-close (find-off-mac "rs_card_close" (_fun f:-> _void)))
(define rs-card-kept (find-off-mac "rs_card_kept" (_fun f:-> _size)))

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
