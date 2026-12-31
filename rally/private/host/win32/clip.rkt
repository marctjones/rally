#lang racket/base
;; What the Windows clipboard holds, as Rally's clips (layer 3, Windows only; rally #380): each form in the formats other
;; programs know it by. backend.rkt opens and closes the clipboard and calls these.
;;
;;   (clip->formats clip)     (list (cons format bytes) ...), in the clip's order. Runs the program's code and asks nothing of the
;;                            clipboard, so it is called before that is opened
;;   (put-formats! formats)   they take the place of what the open clipboard held; if there is no memory for them, it keeps that
;;   (held-forms [from])      the forms in the open clipboard, or in another source of formats: a drag's (drag.rkt)
;;   (raw-form form [from])   what it holds of form, or #f: copied out, for decoded
;;   (decoded form raw)       raw as a clip's value, or #f. Runs a decoder, so not while the clipboard is open
;;   (source formats ref)     (formats): their numbers; (ref format proc): (proc handle pointer size) of what is held in one, or #f
;;   (global-of bytes) (call-with-global handle proc)   Windows' memory with these bytes, or #f; and proc on what is in some
(require ffi/unsafe racket/list racket/string "ffi.rkt" "../native/clip-parts.rkt" "../../tree/clipboard.rkt" (only-in "../../drawing/picture.rkt" picture-scale) (only-in "../../drawing/picture-density.rkt" picture-pixels-per-metre)
         (submod "../../drawing/picture.rkt" stored))
(provide clip->formats put-formats! held-forms raw-form decoded (struct-out source) global-of call-with-global)

;; ---- formats -------------------------------------------------------------------------------------------

(define registered (make-hash))   ; name -> number
(define (named name) (hash-ref! registered name (lambda () (RegisterClipboardFormatW name))))
;; The formats a form is read from, the best first.
(define (formats-of form)
  (case form
    [(text) (list CF_UNICODETEXT)]
    [(html) (list (named "HTML Format"))]
    [(rtf) (list (named "Rich Text Format"))]
    [(picture) (list (named "PNG") CF_DIB)]
    [(files) (list CF_HDROP)]
    [else (list (named form))]))

(define longest-name 256)
(define (own-form format)
  (define name (malloc 'atomic-interior (* 2 longest-name)))
  (define n (if (>= format #xC000) (GetClipboardFormatNameW format name longest-name) 0))   ; those with names
  (define s (and (positive? n) (wide->string name n)))
  (and s (regexp-match? #rx"^[A-Za-z0-9-]+([.][A-Za-z0-9-]+)+$" s) s))
(define (held-forms [from the-clipboard])
  (define offered ((source-formats from)))
  (append (filter (lambda (form) (ormap (lambda (f) (memv f offered)) (formats-of form))) '(text html rtf picture files))
          (remove-duplicates (filter-map own-form offered))))

;; ---- writing -------------------------------------------------------------------------------------------

(define (u32 n) (integer->integer-bytes n 4 #f #f))
(define (u16 n) (integer->integer-bytes n 2 #f #f))
(define (wide-z s) (bytes-append (string->bytes/utf-16 s) (bytes 0 0)))

(define (clip->formats c)
  (append*
   (for/list ([part (in-list (made-parts c))])
     (define v (cdr part))
     (define ids (formats-of (car part)))
     (case (car part)
       [(text) (list (cons (car ids) (wide-z (string-replace (string-replace v "\r\n" "\n") "\n" "\r\n"))))]
       [(html) (list (cons (car ids) (html->bytes v)))]
       [(rtf) (list (cons (car ids) (bytes-append (string->bytes/latin-1 v (char->integer #\?)) (bytes 0))))]
       ;; Windows makes no picture of a PNG for the programs that know only its own
       [(picture) (list (cons (car ids) v) (cons (cadr ids) (picture->dib (clip-ref c 'picture))))]
       ;; DROPFILES: where the names begin, a point and a flag that only a drop has, and that they are wide
       [(files) (list (cons (car ids) (bytes-append (u32 20) (make-bytes 12) (u32 1)
                                                    (apply bytes-append (map wide-z v)) (bytes 0 0))))]
       [else (list (cons (car ids) v))]))))

;; "HTML Format" is UTF-8 after a header that says where the document and the copied part of it are, in bytes.
(define (html->bytes s)
  (define-values (before part after)
    (cond
      [(regexp-match #px"^(.*<(?i:body)[^>]*>)(.*)(</(?i:body)\\s*>.*)$" s) => (lambda (m) (values (cadr m) (caddr m) (cadddr m)))]
      [else (values "<html><body>" s "</body></html>")]))
  (define head (string->bytes/utf-8 (string-append before "<!--StartFragment-->")))
  (define middle (string->bytes/utf-8 part))
  (define tail (string->bytes/utf-8 (string-append "<!--EndFragment-->" after)))
  (define (digits n) (define d (number->string n)) (string-append (make-string (- 10 (string-length d)) #\0) d))
  (define (header . at)
    (string->bytes/utf-8
     (string-append* "Version:0.9\r\n"
                     (for/list ([name (in-list '("StartHTML" "EndHTML" "StartFragment" "EndFragment"))] [n (in-list at)])
                       (string-append name ":" (digits n) "\r\n")))))
  (define start (bytes-length (header 0 0 0 0)))
  (define from (+ start (bytes-length head)))
  (define to (+ from (bytes-length middle)))
  (bytes-append (header start (+ to (bytes-length tail)) from to) head middle tail (bytes 0)))

;; A device-independent bitmap: a BITMAPINFOHEADER and 32-bit pixels, the last row first. It has no transparency that programs
;; agree on, so the picture is put on white. A picture's stored pixels are premultiplied BGRA. One with another scale than 1 says how many
;; pixels it has to a metre, as its PNG does.
(define (picture->dib p)
  (define-values (w h) (values (picture-wide p) (picture-high p)))
  (define stored (picture-stored p))
  (define stride (* 4 w))
  (define pixels (make-bytes (* stride h)))
  (for ([y (in-range h)])
    (define from (* stride y))
    (define to (* stride (- h y 1)))
    (for ([i (in-range 0 stride 4)])
      (define white (- 255 (bytes-ref stored (+ from i 3))))
      (for ([k (in-range 3)]) (bytes-set! pixels (+ to i k) (min 255 (+ white (bytes-ref stored (+ from i k))))))
      (bytes-set! pixels (+ to i 3) 255)))
  (define metre (if (= 1 (picture-scale p)) 0 (picture-pixels-per-metre (picture-scale p))))
  (bytes-append (u32 40) (u32 w) (u32 h) (u16 1) (u16 32) (u32 0) (u32 (bytes-length pixels)) (u32 metre) (u32 metre) (make-bytes 8) pixels))

(define (global-of bs)
  (define h (GlobalAlloc GMEM_MOVEABLE (max 1 (bytes-length bs))))
  (define p (and h (GlobalLock h)))
  (cond [p (memcpy p bs (bytes-length bs)) (GlobalUnlock h) h]
        [else (when h (GlobalFree h)) #f]))
(define (put-formats! formats)
  (define handles (map (lambda (f) (global-of (cdr f))) formats))
  (cond
    [(andmap values handles)
     (EmptyClipboard)
     ;; the clipboard owns the memory once SetClipboardData takes it; else it is ours to free
     (for ([f (in-list formats)] [h (in-list handles)])
       (unless (SetClipboardData (car f) h) (GlobalFree h)))]
    [else
     (for ([h (in-list handles)] #:when h) (GlobalFree h))
     (log-error "rally win32: no memory for what is copied")]))

;; ---- reading -------------------------------------------------------------------------------------------

(struct source (formats ref))
(define (call-with-global h proc)
  (define p (and h (GlobalLock h)))
  (and p (begin0 (proc h p (GlobalSize h)) (GlobalUnlock h))))
(define the-clipboard
  (source (lambda () (let loop ([f (EnumClipboardFormats 0)]) (if (zero? f) '() (cons f (loop (EnumClipboardFormats f))))))
          (lambda (format proc)
            (call-with-global (and (not (zero? (IsClipboardFormatAvailable format))) (GetClipboardData format)) proc))))
(define ((copied form) h p size)
  (and (fits? form size 'bytes)
       (let ([bs (make-bytes size)])
         (memcpy bs p size)
         bs)))
;; Text ends at its zero, and where the memory ends when another program left that out.
(define (text-in h p size)
  (define most (quotient size 2))
  (define n (let loop ([n 0]) (if (or (= n most) (zero? (ptr-ref p _uint16 n))) n (loop (add1 n)))))
  (and (fits? 'text n) (wide->string p n)))

(define (raw-form form [from the-clipboard])
  (define call-with-held (source-ref from))
  (define formats (formats-of form))
  (case form
    [(text) (call-with-held (car formats) text-in)]
    [(files) (call-with-held (car formats) (lambda (h p size) (and (fits? form size 'bytes) (whole-file-list? p size) (files-in h))))]
    [(picture) (or (call-with-held (car formats) (copied form))
                   (let ([dib (call-with-held (cadr formats) (copied form))]) (and dib (cons 'dib dib))))]
    [else (call-with-held (car formats) (copied form))]))

;; Whether a DROPFILES of another program's, whose first number says where its names begin and whose last says whether they are wide,
;; has the empty name that ends the list within its memory. Windows' own reader looks for that without an end.
(define-abi-fact DROPFILES-SIZE 20 #:c "sizeof(DROPFILES)")
(define-abi-fact DROPFILES-WIDE 16 #:c "offsetof(DROPFILES, fWide)")
(define (whole-file-list? p size)
  (and (>= size DROPFILES-SIZE)
       (let ([unit (if (zero? (ptr-ref p _int32 'abs DROPFILES-WIDE)) _uint8 _uint16)])
         (define from (ptr-ref p _uint32 0))
         (define wide (ctype-sizeof unit))
         (and (>= from DROPFILES-SIZE)
              (let loop ([at from] [ended? #t])
                (and (<= (+ at wide) size)
                     (let ([zero (zero? (ptr-ref p unit 'abs at))])
                       (or (and zero ended?) (loop (+ at wide) zero)))))))))
(define (files-in h)
  (define paths
    (for/list ([i (in-range (DragQueryFileW h #xFFFFFFFF #f 0))])
      (define n (DragQueryFileW h i #f 0))
      (define name (malloc 'atomic-interior (* 2 (add1 n))))
      (DragQueryFileW h i name (add1 n))
      (wide->string name n)))
  (and (pair? paths) paths))

(define (decoded form raw)
  (case form
    [(text) (string-replace raw "\r\n" "\n")]
    [(html) (html-in raw)]
    [(rtf) (bytes->string/latin-1 (car (regexp-match #rx#"^[^\0]*" raw)))]
    [(picture) (let ([file (if (pair? raw) (dib->bmp (cdr raw)) raw)]) (and file (picture-from file)))]
    [else raw]))

;; The copied part, or #f where the header is not one.
(define (html-in raw)
  (define (offset name)
    (define m (regexp-match (byte-pregexp (bytes-append name #":\\s*([0-9]+)")) raw))
    (and m (string->number (bytes->string/latin-1 (cadr m)))))
  (define from (offset #"StartFragment"))
  (define to (offset #"EndFragment"))
  (and from to (<= from to (bytes-length raw)) (bytes->string/utf-8 (subbytes raw from to) #\?)))

;; A bitmap's file is a header with where the pixels begin, and then what the clipboard has. #f when they would begin past its end.
(define (dib->bmp dib)
  (cond
    [(< (bytes-length dib) 40) dib]   ; none that can be read
    [else
     (define (at i size) (integer-bytes->integer dib #f #f i (+ i size)))
     (define info (at 0 4))
     (define-values (depth compression used) (values (at 14 2) (at 16 4) (at 32 4)))
     (define colors (cond [(positive? used) used] [(<= depth 8) (expt 2 depth)] [else 0]))
     (define masks (if (and (= info 40) (= compression 3)) 12 0))   ; BI_BITFIELDS
     (define-values (pixels end) (values (+ 14 info masks (* 4 colors)) (+ 14 (bytes-length dib))))
     (and (<= pixels end) (bytes-append #"BM" (u32 end) (u32 0) (u32 pixels) dib))]))
