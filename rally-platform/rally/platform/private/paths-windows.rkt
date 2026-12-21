#lang racket/base
;; Windows paths: SHGetKnownFolderPath for RoamingAppData (configuration and data, which follow a
;; roaming profile) and LocalAppData (cache and logs, which stay on the machine). The environment
;; variables APPDATA and LOCALAPPDATA are not read: a process can be started without them, and
;; the known-folder API answers for a redirected profile too.
(require (rename-in racket/contract/base [-> c->]) ffi/unsafe "../paths.rkt" "utf16.rkt")
(provide (contract-out [windows-paths-backend (c-> paths-backend?)]
                       [guid->bytes (c-> string? bytes?)]))

(define (windows-paths-backend)
  (make-paths-backend
   #:name 'windows
   #:app-paths (lambda (name)
                 (define roaming (build-path (known-folder FOLDERID_RoamingAppData) name))
                 (define local (build-path (known-folder FOLDERID_LocalAppData) name))
                 (app-dirs roaming roaming (build-path local "Cache") (build-path local "Logs")))))

;; "{3EB685DB-65F9-4CF6-A03A-E3EF65729F3D}" as a GUID's 16 bytes: three little-endian fields, then
;; eight bytes in order.
(define (guid->bytes s)
  (define hex (regexp-replace* #rx"[{}-]" s ""))
  (define (field start len) (string->number (substring hex start (+ start len)) 16))
  (bytes-append (integer->integer-bytes (field 0 8) 4 #f #f)
                (integer->integer-bytes (field 8 4) 2 #f #f)
                (integer->integer-bytes (field 12 4) 2 #f #f)
                (apply bytes (for/list ([i 8]) (field (+ 16 (* 2 i)) 2)))))

(define FOLDERID_RoamingAppData (guid->bytes "{3EB685DB-65F9-4CF6-A03A-E3EF65729F3D}"))
(define FOLDERID_LocalAppData (guid->bytes "{F1B32785-6FBA-4FCF-9D55-7B8E7F157091}"))

(define windows? (eq? (system-type) 'windows))
(define shell32 (and windows? (ffi-lib "shell32.dll")))
(define ole32 (and windows? (ffi-lib "ole32.dll")))
(define SHGetKnownFolderPath
  (and shell32 (get-ffi-obj "SHGetKnownFolderPath" shell32
                            (_fun #:abi 'stdcall _bytes _uint32 _pointer (out : (_ptr o _pointer))
                                  -> (hr : _int32) -> (values hr out)))))
(define CoTaskMemFree (and ole32 (get-ffi-obj "CoTaskMemFree" ole32 (_fun #:abi 'stdcall _pointer -> _void))))

;; The wide string at p, up to its NUL.
(define (wide-string-at p)
  (define n (let loop ([i 0]) (if (zero? (ptr-ref p _uint16 i)) i (loop (add1 i)))))
  (define bs (make-bytes (* 2 n)))
  (memcpy bs p (* 2 n))
  (utf16le->string bs))

(define (known-folder id)
  (define-values (hr p) (SHGetKnownFolderPath id 0 #f))
  (unless (zero? hr)
    (when p (CoTaskMemFree p))
    (raise (exn:fail:filesystem (format "app-paths: SHGetKnownFolderPath failed (HRESULT ~x)"
                                        (bitwise-and hr #xFFFFFFFF))
                                (current-continuation-marks))))
  (begin0 (string->path (wide-string-at p)) (CoTaskMemFree p)))

(module+ test
  (require rackunit)
  (check-equal? (guid->bytes "{3EB685DB-65F9-4CF6-A03A-E3EF65729F3D}")
                (bytes #xDB #x85 #xB6 #x3E #xF9 #x65 #xF6 #x4C #xA0 #x3A #xE3 #xEF #x65 #x72 #x9F #x3D)))
