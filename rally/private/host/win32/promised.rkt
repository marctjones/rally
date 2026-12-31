#lang racket/base
;; Files that a drag from another application only promises (layer 3; rally #577): an attachment out of Outlook, a file inside a
;; ZIP archive. The data object has a list of names, CFSTR_FILEDESCRIPTOR, and gives the contents of each when asked.
;;
;;   (promised-files? formats)      whether a drag with these formats has them and no files that exist already
;;   (promised-in memory-ref)       what is promised, (list (promised name folder? size) ...), or '(); (memory-ref format proc) as
;;                                  clip.rkt's source has it. In atomic mode
;;   (write-promised! object files folder)   -> the complete paths of what is new in folder, as strings. Asks the data object for each
;;                                  file and writes it; a file that does not come is left out. The caller keeps the object meanwhile
;;   (read-descriptors bytes)       the list in FILEGROUPDESCRIPTORW's bytes, which another program made
;;   (safe-parts name)              its parts, for a path inside a folder; or #f
(require (rename-in racket/contract/base [-> c:->]) racket/file racket/list racket/path racket/string ffi/unsafe ffi/unsafe/atomic "ffi.rkt" "com-object.rkt" "../native/clip-parts.rkt")
(provide (contract-out [struct promised ([name string?] [folder? boolean?] [size (or/c #f exact-nonnegative-integer?)])]
                       [promised-files? (c:-> (listof exact-nonnegative-integer?) boolean?)]
                       [promised-in (c:-> procedure? (listof promised?))]
                       [write-promised! (c:-> cpointer? (listof promised?) path-string? (listof string?))]
                       [read-descriptors (c:-> bytes? (listof promised?))]
                       [safe-parts (c:-> string? (or/c #f (listof string?)))]))

;; size: in bytes, or #f where it is not said
(struct promised (name folder? size) #:transparent)

(define descriptors (and windows? (RegisterClipboardFormatW "FileGroupDescriptorW")))
(define contents (and windows? (RegisterClipboardFormatW "FileContents")))
(define (promised-files? formats) (and (memv descriptors formats) (not (memv CF_HDROP formats)) #t))

;; ---- their names ---------------------------------------------------------------------------------------

;; FILEDESCRIPTORW: flags, then what is not read here, the attributes, three times, the size's higher and lower half, and a name
;; of 260 units that ends at its zero.
(define-abi-fact DESCRIPTOR-SIZE 592 #:c "sizeof(FILEDESCRIPTORW)")
(define-abi-fact ATTRIBUTES-AT 36 #:c "offsetof(FILEDESCRIPTORW, dwFileAttributes)")
(define-abi-fact SIZE-AT 64 #:c "offsetof(FILEDESCRIPTORW, nFileSizeHigh)")
(define-abi-fact SIZE-LOW-AT 68 #:c "offsetof(FILEDESCRIPTORW, nFileSizeLow)")
(define-abi-fact NAME-AT 72 #:c "offsetof(FILEDESCRIPTORW, cFileName)")
(define-abi-fact NAME-UNITS 260 #:c "sizeof(FILEDESCRIPTORW::cFileName) / sizeof(WCHAR)")
(define attributes-bit 2) (define size-bit 6)     ; bits
(define directory-bit 4)                 ; a bit too
(define (read-descriptors bs)
  (define (u32 at) (integer-bytes->integer bs #f #f at (+ at 4)))
  (define room (max 0 (quotient (- (bytes-length bs) 4) DESCRIPTOR-SIZE)))
  (for*/list ([i (in-range (if (zero? room) 0 (min room (u32 0))))]
              [at (in-value (+ 4 (* i DESCRIPTOR-SIZE)))]
              [flags (in-value (u32 at))]
              [end (in-value (for/first ([n (in-range (add1 NAME-UNITS))]
                                         #:when (or (= n NAME-UNITS) (zero? (integer-bytes->integer bs #f #f (+ at NAME-AT (* 2 n)) (+ at NAME-AT (* 2 n) 2)))))
                               n))]
              #:unless (zero? end))
    (promised (bytes->string/utf-16 (subbytes bs (+ at NAME-AT) (+ at NAME-AT (* 2 end))))
              (and (bitwise-bit-set? flags attributes-bit) (bitwise-bit-set? (u32 (+ at ATTRIBUTES-AT)) directory-bit))
              (and (bitwise-bit-set? flags size-bit) (+ (* (u32 (+ at SIZE-AT)) (expt 2 32)) (u32 (+ at SIZE-LOW-AT)))))))
(define (promised-in ref)
  (define bs
    (ref descriptors (lambda (h p size)
                       (and (>= size 4) (fits? 'files size 'bytes)
                            (let ([bs (make-bytes size)]) (memcpy bs p size) bs)))))
  (if bs (read-descriptors bs) '()))

;; A name is another program's: it may say folders, as "photos\\one.jpg", but none outside the one it is put in, no drive or stream, and
;; none of the devices that Windows has in every folder. -> its parts, or #f for one that is no such name
(define (safe-parts name)
  (define parts (regexp-split #rx"[/\\]" name))
  (and (for/and ([part (in-list parts)])
         (and (not (regexp-match? #rx"\0" part)) (not (regexp-match? #px"^[. ]*$|[<>:\"|?*\u0001-\u001F]|[. ]$" part))
              (not (regexp-match? #px"^(?i:con|prn|aux|nul|conin\\$|conout\\$|com[0-9¹²³]|lpt[0-9¹²³])\\s*([.].*)?$" part))))
       parts))

;; ---- their contents ------------------------------------------------------------------------------------

(define get-data! (com-call 3 'IDataObject::GetData _pointer _pointer))
(define read! (com-call 3 'IStream::Read _pointer _ULONG _pointer))
(define seek! (com-call 5 'IStream::Seek _int64 _DWORD _pointer))
(define copy-storage! (com-call 7 'IStorage::CopyTo _DWORD _pointer _pointer _pointer))
(define commit! (com-call 9 'IStorage::Commit _DWORD))
(define-ole32 ReleaseStgMedium (_wfun _pointer -> _void))
(define-ole32 StgCreateDocfile (_wfun _pointer _DWORD _DWORD (storage : (_ptr o _pointer atomic-interior)) -> (result : _HRESULT)
                                      -> (and (not (negative? result)) storage)))
(define STGM_CREATE-READWRITE-ALONE #x1012)
(define TYMED_HGLOBAL 1) (define TYMED_ISTREAM 4) (define TYMED_ISTORAGE 8)
(define (zeroed n) (define p (malloc n 'atomic-interior)) (memset p 0 n) p)

;; The medium with the contents of the file at this index, or #f
(define DVASPECT_CONTENT 1)
(define (medium-of object index)
  (define wanted (make-FORMATETC contents #f DVASPECT_CONTENT index (bitwise-ior TYMED_HGLOBAL TYMED_ISTREAM TYMED_ISTORAGE)))
  (define medium (make-STGMEDIUM 0 #f #f))
  (and (not (negative? (get-data! object wanted medium))) medium))

(define piece (* 64 1024))
(define (write-contents! medium size path)
  (define kind (STGMEDIUM-tymed medium))
  (define given (STGMEDIUM-hGlobal medium))
  (cond
    [(not given) #f]
    [(= kind TYMED_ISTREAM)
     (define buffer (zeroed piece))
     (define count (zeroed (ctype-sizeof _ULONG)))
     (call-as-atomic (lambda () (seek! given 0 0 #f)))    ; some give it where they stopped writing
     (call-with-output-file path
       (lambda (out)
         ;; a piece at a time, so that other threads have their turn
         (let loop ()
           (define result (call-as-atomic (lambda () (ptr-set! count _uint32 0) (read! given buffer piece count))))
           (define n (min piece (ptr-ref count _uint32)))
           (cond [(negative? result) #f]
                 [(zero? n) #t]
                 [else (write-bytes (let ([bs (make-bytes n)]) (memcpy bs buffer n) bs) out) (loop)]))))]
    [(= kind TYMED_HGLOBAL)
     (define bs
       (call-as-atomic
        (lambda ()
          (define p (GlobalLock given))
          (and p
               ;; the memory may be larger than what is in it
               (let* ([n (if size (min size (GlobalSize given)) (GlobalSize given))] [bs (make-bytes n)])
                 (memcpy bs p n)
                 (GlobalUnlock given)
                 bs)))))
     (and bs (call-with-output-file path (lambda (out) (write-bytes bs out) #t)))]
    ;; a message out of Outlook is a compound file
    [(= kind TYMED_ISTORAGE)
     (define name (wide-string (path->string path) 'atomic-interior))
     (call-as-atomic
      (lambda ()
        (define to (StgCreateDocfile name STGM_CREATE-READWRITE-ALONE 0))
        (and to
             (begin0 (and (not (negative? (copy-storage! given 0 #f #f to))) (not (negative? (commit! to 0))))
                     (com-give-back! to)))))]
    [else #f]))

(define (write-promised! object files folder)
  (define base (path->complete-path folder))
  ;; the first part of a name -> the name it has in the folder, since another drag may have left one there
  (define tops (make-hash))
  (define (place-of parts)
    (define top (hash-ref! tops (string-downcase (car parts)) (lambda () (unused base (car parts)))))
    (apply build-path base top (cdr parts)))
  (define there
    (for/list ([f (in-list files)] [i (in-naturals)])
      (define parts (safe-parts (promised-name f)))
      (define written?
        (and parts
             (with-handlers ([exn:fail? (lambda (e) (log-warning "rally win32: a file that was dropped could not be written: ~a" (exn-message e)) #f)])
               ;; two files of one name, side by side, are both kept
               (when (and (null? (cdr parts)) (not (promised-folder? f))) (hash-remove! tops (string-downcase (car parts))))
               (define path (place-of parts))
               (make-directory* (if (promised-folder? f) path (path-only path)))
               (or (promised-folder? f)
                   (let ([medium (call-as-atomic (lambda () (medium-of object i)))])
                     (and medium
                          (dynamic-wind
                           void
                           (lambda () (or (write-contents! medium (promised-size f) path)
                                          (begin (when (file-exists? path) (delete-file path)) #f)))
                           (lambda () (call-as-atomic (lambda () (ReleaseStgMedium medium)))))))))))
      (cond [written? (path->string (build-path base (hash-ref tops (string-downcase (car parts)))))]
            [else (log-warning "rally win32: a promised file did not come: ~a" (promised-name f)) #f])))
  (remove-duplicates (filter values there)))
;; name, or "name (2)" and so on, where the folder has none such
(define (unused folder name)
  (define-values (stem ending)
    (let ([m (regexp-match #rx"^(.+)([.][^.]*)$" name)]) (if m (values (cadr m) (caddr m)) (values name ""))))
  (for/first ([n (in-naturals 1)]
              #:do [(define try (if (= n 1) name (format "~a (~a)~a" stem n ending)))]
              #:unless (let ([p (build-path folder try)]) (or (file-exists? p) (directory-exists? p) (link-exists? p))))
    try))

(module+ test
  (require rackunit)
  (define (descriptor name #:folder? [folder? #f] #:size [size #f])
    (define bs (make-bytes DESCRIPTOR-SIZE))
    (define (u32! at n) (integer->integer-bytes n 4 #f #f bs at))
    (u32! 0 (bitwise-ior (if folder? 4 0) (if size 64 0)))
    (u32! ATTRIBUTES-AT (if folder? 16 0))
    (when size (u32! SIZE-AT (quotient size (expt 2 32))) (u32! SIZE-LOW-AT (remainder size (expt 2 32))))
    (bytes-copy! bs NAME-AT (string->bytes/utf-16 name))
    bs)
  (define (group count . ds) (apply bytes-append (integer->integer-bytes count 4 #f #f) ds))
  (check-equal? (read-descriptors (group 3 (descriptor "Bericht ü.pdf" #:size 5000000000) (descriptor "photos" #:folder? #t) (descriptor "photos\\1.jpg")))
                (list (promised "Bericht ü.pdf" #f 5000000000) (promised "photos" #t #f) (promised "photos\\1.jpg" #f #f)))
  (check-equal? (length (read-descriptors (group 4000000000 (descriptor "a")))) 1 "no more than there is memory for")
  (check-equal? (read-descriptors (group 1 (descriptor (make-string 260 #\x)))) (list (promised (make-string 260 #\x) #f #f)) "a name with no zero")
  (check-equal? (map read-descriptors (list #"" #"\1\0\0\0" (group 1 (descriptor "")))) '(() () ()))
  (check-equal? (safe-parts "photos\\one two.jpg") '("photos" "one two.jpg"))
  (for ([bad '("" ".." "..\\x" "a\\..\\..\\b" "\\\\server\\share" "C:\\x" "C:x" "a.txt:stream" "NUL" "nul.txt" "com1" "a\\CON.log" "x." "x " "a\0b" "/etc/x")])
    (check-false (safe-parts bad) bad)))
