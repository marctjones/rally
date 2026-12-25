#lang racket/base
;; The Mac's clipboard (layer 3, macOS only; rally #43): NSPasteboard as a clipboard.rkt clipboard, with every form.
;;
;;   cocoa-clipboard                  the service the backend lists: the general pasteboard, which answers at once
;;   (use-private-pasteboard!)        from now on a pasteboard of this process's own, so that the host checks neither
;;                                    touch the person's nor meet another run of themselves there
;; and for any pasteboard, a dragging one (drag.rkt) too:
;;   (pasteboard-files pb)            its files, as complete path strings
;;   (pasteboard-forms pb)            the forms it holds, best first
;;   (pasteboard-ref get form)        the value in a form of the pasteboard that (get) gives, or #f. Not to be called in a pool
;;   (raw-ref pb form most)          as pasteboard-ref, not decoded, for a caller that is in a pool. most: the pixels a picture may have, or #f
;;   (made-parts clip)                a clip's forms with their values made, a picture as PNG. Not to be called in a pool
;;   (pasteboard-items made)          -> retained NSPasteboardItems with made-parts' values
;;
;; A clip's values are made before the pasteboard is touched, and pictures are decoded after: an autorelease pool is
;; atomic (ffi.rkt), and neither a program's procedure nor a decoder belongs in one. So a part made by a procedure is
;; made when the clip is copied, not when another program asks (NSPasteboardItemDataProvider would do that; not built).
;; A picture goes out as PNG and comes in from PNG or TIFF, which is what most Mac programs copy.
(require ffi/unsafe racket/list "ffi.rkt" "../native/clip-parts.rkt" (only-in "../../tree/clipboard.rkt" clipboard) (only-in "../../drawing/gfx.rkt" current-picture-limit))
(provide cocoa-clipboard use-private-pasteboard! pasteboard-files pasteboard-forms pasteboard-ref raw-ref made-parts pasteboard-items)

(import-class NSPasteboard NSPasteboardItem NSArray NSData NSURL NSBitmapImageRep NSDictionary)
(define-appkit NSPasteboardTypeString _id)
(define-appkit NSPasteboardTypeHTML _id)
(define-appkit NSPasteboardTypeRTF _id)
(define-appkit NSPasteboardTypePNG _id)
(define-appkit NSPasteboardTypeTIFF _id)
(define-appkit NSPasteboardTypeFileURL _id)
(define png-file-type 4)   ; NSBitmapImageFileTypePNG

(define private-pasteboard #f)
(define (use-private-pasteboard!)
  (set! private-pasteboard (with-autorelease (tell (tell NSPasteboard pasteboardWithUniqueName) retain))))
(define (pasteboard) (or private-pasteboard (tell NSPasteboard generalPasteboard)))

;; ---- inside a pool ---------------------------------------------------------------------------------

(define (own-type form) (cast form _NSString _id))
(define (ns-data bs) (tell NSData dataWithBytes: #:type _bytes bs length: #:type _NSUInteger (bytes-length bs)))
(define (data-bytes d form)
  (and d (fits? form (tell #:type _NSUInteger d length) 'bytes)
       (let* ([n (tell #:type _NSUInteger d length)] [bs (make-bytes n)])
           (unless (zero? n) (memcpy bs (tell #:type _pointer d bytes) n))
           bs)))
(define (bytes-of pb type form) (data-bytes (tell pb dataForType: type) form))
(define (string-of pb type form)
  (define s (tell pb stringForType: type))
  (and s (fits? form (tell #:type _NSUInteger s length)) (ns->string s)))
(define (items-of a)
  (if a (for/list ([i (in-range (tell #:type _NSUInteger a count))]) (tell a objectAtIndex: #:type _NSUInteger i)) '()))

(define (pasteboard-files pb)
  (for*/list ([item (in-list (items-of (tell pb pasteboardItems)))]
              [s (in-value (tell item stringForType: NSPasteboardTypeFileURL))] #:when s
              [url (in-value (tell NSURL URLWithString: s))] #:when url
              [path (in-value (ns->string (tell url path)))] #:when path)   ; a file reference is resolved
    path))

;; PNG bytes of the picture on pb, whatever of the two kinds it holds; or #f. A TIFF is made into a PNG here, by the system, so one of
;; more than most pixels is not: then it is (cons wide high).
(define (png-of pb most)
  (or (bytes-of pb NSPasteboardTypePNG 'picture)
      (let* ([tiff (tell pb dataForType: NSPasteboardTypeTIFF)]
             [rep (and tiff (tell NSBitmapImageRep imageRepWithData: tiff))])
        (define-values (wide high)
          (if rep (values (tell #:type _NSInteger rep pixelsWide) (tell #:type _NSInteger rep pixelsHigh)) (values 0 0)))
        (cond [(not rep) #f]
              [(and most (> (* wide high) most)) (cons wide high)]
              [else (data-bytes (tell rep representationUsingType: #:type _NSUInteger png-file-type
                                      properties: (tell NSDictionary dictionary)) 'picture)]))))

;; What pb holds of form, not yet decoded: a picture as png-of has it. #f: nothing. most: how many pixels one may have.
(define (raw-ref pb form most)
  (case form
    [(text) (string-of pb NSPasteboardTypeString form)]
    [(html) (string-of pb NSPasteboardTypeHTML form)]
    [(rtf) (let ([bs (bytes-of pb NSPasteboardTypeRTF form)]) (and bs (bytes->string/latin-1 bs)))]
    [(picture) (png-of pb most)]
    [(files) (let ([files (pasteboard-files pb)]) (and (pair? files) files))]
    [else (bytes-of pb (own-type form) form)]))

;; A type of another program's that may be a form of its own: named as a reverse domain name, and not one of the system's,
;; nor the mark a drag of Rally's has.
(define (own-form? name)
  (and (regexp-match? #rx"^[A-Za-z0-9-]+([.][A-Za-z0-9-]+)+$" name)
       (not (regexp-match? #rx"^(public|com[.]apple|dyn|org[.]nspasteboard|io[.]github[.]marctjones[.]rally)[.]" name))))
(define (pasteboard-forms pb)
  (define names (filter values (map ns->string (items-of (tell pb types)))))
  (define (has? type) (and (member (ns->string type) names) #t))
  (append (if (has? NSPasteboardTypeString) '(text) '())
          (if (has? NSPasteboardTypeHTML) '(html) '())
          (if (has? NSPasteboardTypeRTF) '(rtf) '())
          (if (or (has? NSPasteboardTypePNG) (has? NSPasteboardTypeTIFF)) '(picture) '())
          (if (has? NSPasteboardTypeFileURL) '(files) '())
          (filter own-form? names)))

;; made: (form . value) in the clip's order, a picture already as PNG bytes. One item has every form and the first
;; file; each other file is an item of its own, as the Finder copies them.
(define (pasteboard-items made)
  (define (item) (tell (tell NSPasteboardItem alloc) init))
  (define (set-string! i s type) (void (tell #:type _BOOL i setString: #:type _NSString s forType: type)))
  (define (set-data! i bs type) (void (tell #:type _BOOL i setData: (ns-data bs) forType: type)))
  (define (file-url path) (ns->string (tell (tell NSURL fileURLWithPath: #:type _NSString path) absoluteString)))
  (define main (item))
  (define others
    (for/fold ([others '()] #:result (reverse others)) ([part (in-list made)])
      (define v (cdr part))
      (case (car part)
        [(text) (set-string! main v NSPasteboardTypeString) others]
        [(html) (set-string! main v NSPasteboardTypeHTML) others]
        [(rtf) (set-data! main (string->bytes/latin-1 v (char->integer #\?)) NSPasteboardTypeRTF) others]
        [(picture) (set-data! main v NSPasteboardTypePNG) others]
        [(files)
         (set-string! main (file-url (first v)) NSPasteboardTypeFileURL)
         (for/fold ([others others]) ([path (in-list (rest v))])
           (define i (item))
           (set-string! i (file-url path) NSPasteboardTypeFileURL)
           (cons i others))]
        [else (set-data! main v (own-type (car part))) others])))
  (cons main others))
(define (write! pb made)
  (define items (pasteboard-items made))
  (tellv pb clearContents)
  (void (tell #:type _BOOL pb writeObjects:
              (tell NSArray arrayWithObjects: #:type (_list i _id) items count: #:type _NSUInteger (length items))))
  (for ([i (in-list items)]) (tellv i release)))

;; ---- the service ------------------------------------------------------------------------------------

(define (decoded form raw) (if (eq? form 'picture) (picture-from raw) raw))
(define (pasteboard-raw get form)
  (define most (current-picture-limit))     ; read out here: a pool is atomic
  (with-autorelease (raw-ref (get) form most)))
(define (pasteboard-ref get form)
  (define raw (pasteboard-raw get form))
  (and raw (decoded form raw)))

(define cocoa-clipboard
  (clipboard
   ;; the first wanted form it holds that can be read: a picture that does not decode, or is too large, is passed over
   (lambda (wanted on-answer)
     (let loop ([wanted wanted])
       (cond
         [(null? wanted) (on-answer #f #f)]
         [else
          (define form (car wanted))
          (define raw (pasteboard-raw pasteboard form))
          (call-with-decoded form (lambda () (and raw (decoded form raw)))
                             (lambda (v) (if v (on-answer form v) (loop (cdr wanted)))))])))
   (lambda (c)
     (define made (made-parts c))
     (with-autorelease (write! (pasteboard) made)))
   (lambda (on-forms) (on-forms (with-autorelease (pasteboard-forms (pasteboard)))))))
